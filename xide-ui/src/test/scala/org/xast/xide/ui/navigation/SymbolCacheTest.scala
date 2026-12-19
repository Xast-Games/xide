package org.xast.xide.ui.navigation

import java.nio.file.{Files, Path}

import org.xast.xide.core.diagnostic.{TextPosition, TextRange}

class SymbolCacheTest extends munit.FunSuite:

   private val dirs = FunFixture[Path](
      setup = _ => Files.createTempDirectory("xide-symbols").toRealPath(),
      teardown = dir => Files.walk(dir).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete),
   )

   private def definition(file: Path, name: String, container: Option[String]): Definition =
      Definition(name, file, TextRange(TextPosition(3, 4), TextPosition(3, 9)), "method", container, library = true)

   dirs.test("saved definitions come back for the same files and queries only"): dir =>
      val root = dir.resolve("crate-1.0.0")
      val lib = root.resolve("src/lib.rs")
      val map = root.resolve("src/map.rs")
      val found = Vector(lib -> Vector(definition(lib, "new", Some("HashMap")), definition(lib, "len", None)), map -> Vector.empty)
      val fingerprint = Fingerprint(2, 1234, 99)

      SymbolCache(dir.resolve("cache"), "queries").save(root, fingerprint, found)

      assertEquals(SymbolCache(dir.resolve("cache"), "queries").load(root, fingerprint), Some(found.toMap))
      assertEquals(SymbolCache(dir.resolve("cache"), "queries").load(root, fingerprint.copy(modified = 100)), None)
      assertEquals(SymbolCache(dir.resolve("cache"), "other queries").load(root, fingerprint), None)
      assertEquals(SymbolCache(dir.resolve("cache"), "queries").load(dir.resolve("other-1.0.0"), fingerprint), None)
