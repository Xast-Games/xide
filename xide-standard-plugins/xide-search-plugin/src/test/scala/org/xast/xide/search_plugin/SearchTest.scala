package org.xast.xide.search_plugin

import java.nio.file.{Files, Path}

class SearchTest extends munit.FunSuite:

   private def found(query: SearchQuery, text: String): Vector[String] =
      Searcher.matchesIn(text, query.pattern.toOption.get).map(m => m.preview.substring(m.from, m.until))

   test("plain text is found anywhere, case is ignored unless asked for"):
      assertEquals(found(SearchQuery("map"), "HashMap::new\nlet map = 1;"), Vector("Map", "map"))
      assertEquals(found(SearchQuery("map", matchCase = true), "HashMap::new\nlet map = 1;"), Vector("map"))
      assertEquals(found(SearchQuery("a.b"), "a.b axb"), Vector("a.b"))

   test("whole words skip matches inside identifiers"):
      assertEquals(found(SearchQuery("map", wholeWord = true), "HashMap map map_x (map)"), Vector("map", "map"))

   test("regular expressions are used as written and a broken one is reported"):
      assertEquals(found(SearchQuery("fn \\w+", regex = true), "fn main() {}\npub fn report"), Vector("fn main", "fn report"))
      assert(SearchQuery("(", regex = true).pattern.isLeft)
      assertEquals(found(SearchQuery("x*", regex = true), "abc xx"), Vector("xx"))

   test("globs match names anywhere, folders with everything inside, and rooted paths from the top"):
      val filter = SearchQuery("x", include = "*.rs, docs", exclude = "**/generated/**, ./tests").files
      assert(filter.accepts("src/main.rs"))
      assert(filter.accepts("main.rs"))
      assert(filter.accepts("docs/guide.md"))
      assert(filter.accepts("a/docs/b/c.txt"))
      assert(!filter.accepts("src/main.scala"))
      assert(!filter.accepts("src/generated/out.rs"))
      assert(!filter.accepts("tests/a.rs"))
      assert(filter.accepts("src/tests/a.rs"))
      assert(SearchQuery("x", include = "src/{a,b}/*.rs").files.accepts("src/b/x.rs"))
      assert(SearchQuery("x").files.accepts("anything/at/all"))

   test("replacing keeps the rest of the line and expands groups in regular expressions"):
      val content = "let map = map + 1;\nno match here\nmap"
      val literal = Replacer.edits(content, SearchQuery("map").pattern.toOption.get, "m", regex = false)
      assertEquals(Replacer.apply(content, literal), "let m = m + 1;\nno match here\nm")

      val query = SearchQuery("(\\w+) = (\\w+)", regex = true)
      val swapped = Replacer.edits("a = b; c = d", query.pattern.toOption.get, query.replacement("$2 = $1"), regex = true)
      assertEquals(Replacer.apply("a = b; c = d", swapped), "b = a; d = c")

      val split = SearchQuery(";", regex = true)
      assertEquals(Replacer.apply("a;b", Replacer.edits("a;b", split.pattern.toOption.get, split.replacement(";\\n"), regex = true)), "a;\nb")

   test("a folder without git is walked without build output, and open editors are searched as they are"):
      val root = Files.createTempDirectory("xide-search")
      Files.createDirectories(root.resolve("src"))
      Files.createDirectories(root.resolve("target"))
      Files.writeString(root.resolve("src/a.rs"), "needle one\nhay")
      Files.writeString(root.resolve("src/b.rs"), "hay")
      Files.writeString(root.resolve("target/c.rs"), "needle")
      Files.write(root.resolve("src/blob.bin"), Array[Byte](0, 1, 2, 'n', 'e', 'e', 'd', 'l', 'e'))

      val files = SearchFiles.list(root)
      assertEquals(files.map(root.relativize(_).toString.replace('\\', '/')).toSet, Set("src/a.rs", "src/b.rs", "src/blob.bin"))

      val pattern = SearchQuery("needle").pattern.toOption.get
      val results = Vector.newBuilder[FileMatches]
      val open = Map(root.resolve("src/b.rs") -> "unsaved needle")
      val limited = Searcher.run(root, files, pattern, SearchQuery("needle").files, open, 20000, () => false, results += _)

      assert(!limited)
      assertEquals(results.result().map(found => root.relativize(found.file).toString.replace('\\', '/') -> found.matches.map(_.line)).toSet, Set("src/a.rs" -> Vector(0), "src/b.rs" -> Vector(0)))

   test("in a git repository ignored files are left out and new ones are searched"):
      val root = Files.createTempDirectory("xide-search-git")
      val git = scala.util.Try(ProcessBuilder("git", "init", "-q").directory(root.toFile).start().waitFor()).toOption

      assume(git.contains(0), "git is not available")

      Files.writeString(root.resolve(".gitignore"), "out/\n")
      Files.createDirectories(root.resolve("out"))
      Files.createDirectories(root.resolve("target"))
      Files.writeString(root.resolve("out/skip.rs"), "x")
      Files.writeString(root.resolve("target/kept.rs"), "x")
      Files.writeString(root.resolve("new.rs"), "x")

      val files = SearchFiles.list(root).map(root.relativize(_).toString.replace('\\', '/')).toSet
      assertEquals(files, Set(".gitignore", "target/kept.rs", "new.rs"))
