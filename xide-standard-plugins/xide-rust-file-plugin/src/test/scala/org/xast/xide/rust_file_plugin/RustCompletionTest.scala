package org.xast.xide.rust_file_plugin

import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit

import org.xast.xide.core.diagnostic.TextPosition
import org.xast.xide.ui.navigation.{Completion, Navigator}

class RustCompletionTest extends munit.FunSuite:

   private val shapes =
      """pub struct Circle {
        |    pub radius: f64,
        |}
        |
        |impl Circle {
        |    pub fn new(radius: f64) -> Self {
        |        Circle { radius }
        |    }
        |
        |    pub fn area(&self) -> f64 {
        |        3.14 * self.radius * self.radius
        |    }
        |
        |    fn grow(&mut self) {
        |        self.
        |    }
        |}
        |
        |pub enum Shape { Round, Square }
        |""".stripMargin

   private val project = FunFixture[(Path, Navigator)](
      setup = _ =>
         val root = Files.createTempDirectory("xide-completion").toRealPath()
         Files.createDirectories(root.resolve("src/geometry"))
         Files.writeString(root.resolve("Cargo.toml"), "[package]\nname = \"demo\"\n")
         Files.writeString(root.resolve("src/main.rs"), "fn main() {}\n")
         Files.writeString(root.resolve("src/lib.rs"), "pub mod geometry;\n")
         Files.writeString(root.resolve("src/geometry/mod.rs"), "pub mod shapes;\n")
         Files.writeString(root.resolve("src/geometry/shapes.rs"), shapes)
         (root, Navigator(List(RustLanguage))),
      teardown = (root, _) =>
         TempDirs.delete(root),
   )

   private def complete(fixture: (Path, Navigator), text: String, marker: String = "|", file: String = "src/main.rs"): Vector[Completion] =
      val (root, navigator) = fixture
      val at = text.indexOf(marker)
      val clean = text.replace(marker, "")
      val line = clean.take(at).count(_ == '\n')
      val column = at - (clean.lastIndexOf('\n', at - 1) + 1)
      navigator.complete(root.resolve(file), clean, TextPosition(line, column)).get.get(30, TimeUnit.SECONDS).items

   private def names(found: Vector[Completion]): Vector[String] =
      found.map(_.name)

   private val main =
      """use demo::geometry::shapes::{Circle, Shape};
        |
        |fn report(circle: &Circle) -> f64 { circle.radius }
        |
        |fn main() {
        |    let circle = Circle::new(2.0);
        |    let area = circle.area();
        |    MARK
        |}
        |""".stripMargin

   project.test("after a dot come the fields and methods of the type of the value"): fixture =>
      val found = names(complete(fixture, main.replace("MARK", "circle.|")))
      assertEquals(found.toSet, Set("radius", "new", "area", "grow"))
      assertEquals(names(complete(fixture, main.replace("MARK", "circle.ar|"))), Vector("area"))

   project.test("after a dot on self come the members of the impl"): fixture =>
      assert(names(complete(fixture, shapes.replace("self.\n", "self.|\n"), file = "src/geometry/shapes.rs")).contains("grow"))

   project.test("after the name of a type come its functions and variants"): fixture =>
      assert(Set("new", "area").subsetOf(names(complete(fixture, main.replace("MARK", "Circle::|"))).toSet))
      assertEquals(names(complete(fixture, main.replace("MARK", "Shape::|"))).toSet, Set("Round", "Square"))

   project.test("a plain name prefers locals, then the file, then the project, and keywords match too"): fixture =>
      val found = complete(fixture, main.replace("MARK", "ar|"))
      assertEquals(found.head, Completion("area", "local", ""))
      assertEquals(names(complete(fixture, main.replace("MARK", "rep|"))).head, "report")
      assert(names(complete(fixture, main.replace("MARK", "whi|"))).contains("while"))
      assert(names(complete(fixture, main.replace("MARK", "Sha|"))).contains("Shape"))

   project.test("a module path lists what the module holds"): fixture =>
      assertEquals(names(complete(fixture, main.replace("MARK", "demo::geometry::|"))), Vector("shapes"))
      assertEquals(names(complete(fixture, main.replace("MARK", "demo::geometry::shapes::|"))).toSet, Set("Circle", "Shape"))
      assertEquals(names(complete(fixture, "use demo::geometry::shapes::Ci|;\n")), Vector("Circle"))

   project.test("the standard library is completed once it is indexed"): fixture =>
      val (root, navigator) = fixture
      navigator.find(root.resolve("src/main.rs"), "fn main() { println!(); }", TextPosition(0, 13)).get.get(60, TimeUnit.SECONDS)
      val thread = names(complete(fixture, "fn main() { std::thread::sl| }\n"))
      assert(thread.contains("sleep"), thread)
      val vec = complete(fixture, "fn main() { let v: Vec<u8> = Vec::new(); v.pu| }\n")
      assert(names(vec).contains("push"), vec)

   project.test("nothing is offered in comments, strings, numbers and names being declared"): fixture =>
      assertEquals(complete(fixture, main.replace("MARK", "// ar|")), Vector.empty)
      assertEquals(complete(fixture, main.replace("MARK", "let s = \"ar|\";")), Vector.empty)
      assertEquals(complete(fixture, main.replace("MARK", "let x = 1|")), Vector.empty)
      assertEquals(complete(fixture, main.replace("MARK", "let ar|")), Vector.empty)
      assertEquals(complete(fixture, main.replace("MARK", "fn ar|")), Vector.empty)

   test("const impls of newer Rust are read as plain impls, keeping every offset"):
      val text = "const impl<T, A: [const] Allocator> Vec<T, A> {}\nimpl<T> const Index<I> for Vec<T> {}\n"
      val normal = RustSymbols.normalize(text)
      assertEquals(normal.length, text.length)
      assertEquals(normal.split("\\s+").filter(_.nonEmpty).toList, List("impl<T,", "A:", "Allocator>", "Vec<T,", "A>", "{}", "impl<T>", "Index<I>", "for", "Vec<T>", "{}"))

   project.test("after a dot come the members of the type first, then those it dereferences to"): fixture =>
      val text =
         """struct Queue;
           |impl Queue { fn submit(&self) {} }
           |struct Holder;
           |impl std::ops::Deref for Holder { type Target = Queue; fn deref(&self) -> &Queue { todo!() } }
           |impl Holder { fn own(&self) {} }
           |fn main(h: Holder) { h.| }
           |""".stripMargin

      val found = names(complete(fixture, text))
      assert(found.indexOf("own") >= 0 && found.indexOf("own") < found.indexOf("submit"), found)

   test("macros 2.0 are read as macro_rules, keeping every offset"):
      val text = "mod a {\n    #[rustc_builtin_macro]\n    pub macro derive($item:item) {}\n}\n#[allow_internal_unstable(core_intrinsics)]\npub macro Clone($item:item) {}\nmacro m() {}\n"
      val normal = RustSymbols.normalize(text)
      assertEquals(normal.length, text.length)
      assertEquals(normal.linesIterator.size, text.linesIterator.size)
      assertEquals(normal.indexOf("derive"), text.indexOf("derive"))
      assertEquals(normal.indexOf("Clone"), text.indexOf("Clone"))
      assertEquals(normal.split("\\s+").filter(_.nonEmpty).toList, List("mod", "a", "{", "#[rustc_builtin_macro]", "macro_rules!", "derive", "{}", "}", "macro_rules!", "Clone", "{}", "macro", "m()", "{}"))

   project.test("a type of the project hides library members of types with the same name, and library free functions need an import"): fixture =>
      val (root, navigator) = fixture
      navigator.find(root.resolve("src/main.rs"), "fn main() { println!(); }", TextPosition(0, 13)).get.get(60, TimeUnit.SECONDS)
      val text = "struct Vec { mine: u8 }\nfn main(v: Vec) { v.| }\n"
      assertEquals(names(complete(fixture, text)), Vector("mine"))
      assert(!names(complete(fixture, "fn main() { slee| }\n")).contains("sleep"))
      assert(names(complete(fixture, "use std::thread::sleep;\nfn main() { slee| }\n")).contains("sleep"))
      assert(names(complete(fixture, "fn main() { HashM| }\n")).contains("HashMap"))

   project.test("a name from another module comes with its import, written from the crate it is used in"): fixture =>
      val (root, _) = fixture
      val shapes = root.resolve("src/geometry/shapes.rs")
      assertEquals(complete(fixture, "fn main() { Circ| }\n").find(_.name == "Circle").flatMap(_.imports), Some(shapes))
      assertEquals(complete(fixture, main.replace("MARK", "Circ|")).find(_.name == "Circle").flatMap(_.imports), None)

      def added(text: String, file: String) = RustSymbols.importing(text, root.resolve(file), shapes, "Circle", "class").map(edit => (edit.range.start.line, edit.text))

      assertEquals(added("use std::fmt;\n\nfn main() {}\n", "src/main.rs"), Some((1, "use demo::geometry::shapes::Circle;\n")))
      assertEquals(added("//! Geometry.\nfn f() {}\n", "src/geometry/mod.rs"), Some((1, "\nuse crate::geometry::shapes::Circle;\n\n")))
      assertEquals(added("use demo::geometry::shapes::Circle;\n", "src/main.rs"), None)

   project.test("a name from a private module of another crate is imported from where the module is declared"): fixture =>
      val (root, _) = fixture
      val other = root.resolve("other")
      Files.createDirectories(other.resolve("src/inner"))
      Files.writeString(other.resolve("Cargo.toml"), "[package]\nname = \"other\"\n")
      Files.writeString(other.resolve("src/lib.rs"), "pub mod open;\nmod inner;\npub use inner::*;\n")
      Files.writeString(other.resolve("src/open.rs"), "pub struct Door;\n")
      Files.writeString(other.resolve("src/inner/mod.rs"), "mod deep;\npub use deep::*;\n")
      Files.writeString(other.resolve("src/inner/deep.rs"), "pub struct Vault;\n")

      def path(file: String, name: String, kind: String = "class") =
         RustSymbols.importing("", root.resolve("src/main.rs"), other.resolve(file), name, kind).map(_.text.trim)

      assertEquals(path("src/open.rs", "Door"), Some("use other::open::Door;"))
      assertEquals(path("src/inner/deep.rs", "Vault"), Some("use other::Vault;"))
      assertEquals(path("src/inner/deep.rs", "hidden_macro", "macro"), Some("use other::hidden_macro;"))
