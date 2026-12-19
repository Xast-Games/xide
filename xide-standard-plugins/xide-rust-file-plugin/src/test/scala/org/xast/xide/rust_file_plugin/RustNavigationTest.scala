package org.xast.xide.rust_file_plugin

import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit

import org.xast.xide.core.diagnostic.TextPosition
import org.xast.xide.plugin.Module
import org.xast.xide.ui.navigation.{Definition, Found, Navigator}

class RustNavigationTest extends munit.FunSuite:

   private val main =
      """use demo::geometry::shapes::Circle;
        |
        |fn new() -> i32 { 0 }
        |
        |fn main() {
        |    let circle = Circle::new(2.0);
        |    let area = circle.area();
        |    let area = area * 2.0;
        |    println!("{}", area);
        |    for i in 0..3 { let area = i; }
        |    report(&circle);
        |}
        |
        |fn report(circle: &Circle) -> f64 {
        |    circle.radius
        |}
        |""".stripMargin

   private val shapes =
      """pub struct Circle {
        |    radius: f64,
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
        |}
        |
        |pub enum Shape { Round, Square }
        |""".stripMargin

   private val patterns =
      """#[derive(Debug, Clone)]
        |struct Pair<T> { left: T, right: T }
        |
        |#[inline]
        |fn split<T: Copy, const N: usize>(items: [T; N]) -> Option<T> {
        |    let [first, .., last] = items;
        |    let (Some(head), tail) = (Some(first), last) else { return None };
        |    let pairs = [(head, tail)].map(|(a, b)| a);
        |    match pairs[0] {
        |        _ if N == 0 => None,
        |        value => Some(value),
        |    }
        |}
        |
        |fn make<T>(left: T, right: T) -> Pair<T> { Pair { left, right } }
        |
        |fn pick(x: Option<i32>) -> i32 { match x { None => 0, Some(v) => v } }
        |""".stripMargin

   private val typed =
      """struct Device { queue: Queue }
        |struct Queue;
        |struct Other;
        |trait Runner { fn run(&self); }
        |impl Queue { fn submit(&self) {} }
        |impl Device { fn new() -> Result<Self, String> { todo!() } fn queue(&self) -> &Queue { &self.queue } fn submit(&self) {} }
        |impl Other { fn submit(&self) {} fn go(&self) { self.submit(); } }
        |fn make() -> Device { todo!() }
        |fn generic<T: Runner>(t: T) { t.run(); }
        |fn main() -> Result<(), String> {
        |    let d = Device::new()?;
        |    d.queue.submit();
        |    d.queue().submit();
        |    let o: Other = Other;
        |    o.submit();
        |    make().submit();
        |    let v: Vec<Other> = Vec::new();
        |    for x in v.iter() { x.submit(); }
        |    let m: Option<Box<Device>> = None;
        |    m.unwrap().submit();
        |    if let Some(found) = v.first() { found.submit(); }
        |    Ok(())
        |}
        |""".stripMargin

   private val chained =
      """struct Queue;
        |struct Other;
        |struct Pair(Queue, Other);
        |struct Holder(Other);
        |struct Wrapper { inner: Vec<Other> }
        |impl std::ops::Deref for Holder { type Target = Queue; fn deref(&self) -> &Queue { todo!() } }
        |impl Queue { fn submit(&self) {} }
        |impl Other { fn submit(&self) {} fn scale(self, by: f32) -> Other { self } }
        |impl Pair { fn go(&self) { self.0.submit(); self.1.submit(); } }
        |fn main() {
        |    let w = Wrapper { inner: Vec::new() };
        |    w.inner.iter().map(|o| o.scale(2.0)).for_each(|o| o.submit());
        |    for (i, o) in w.inner.iter().enumerate() { o.submit(); }
        |    let h = Holder(Other);
        |    h.submit();
        |    let pair = (Queue, Other);
        |    pair.1.submit();
        |    let first = w.inner.iter().filter(|o| true).next().unwrap();
        |    first.submit();
        |}
        |""".stripMargin

   private val project = FunFixture[Path](
      setup = _ =>
         val root = Files.createTempDirectory("xide-navigation").toRealPath()
         Files.createDirectories(root.resolve("src/geometry"))
         Files.writeString(root.resolve("Cargo.toml"), "[package]\nname = \"demo\"\n")
         Files.writeString(root.resolve("src/main.rs"), main)
         Files.writeString(root.resolve("src/lib.rs"), "pub mod geometry;\n")
         Files.writeString(root.resolve("src/geometry/mod.rs"), "pub mod shapes;\n")
         Files.writeString(root.resolve("src/geometry/shapes.rs"), shapes)
         root,
      teardown = root =>
         TempDirs.delete(root),
   )

   private def find(root: Path, line: Int, word: String, nth: Int = 0): Vector[Definition] =
      val text = main.linesIterator.toVector(line)
      val column = Iterator.iterate(text.indexOf(word))(i => text.indexOf(word, i + 1)).drop(nth).next() + 1
      val found = Navigator(List(RustLanguage)).find(root.resolve("src/main.rs"), main, TextPosition(line, column)).get
      found.get(30, TimeUnit.SECONDS).definitions

   private def findIn(root: Path, text: String, line: Int, word: String, nth: Int = 0, offset: Int = 0, file: String = "src/main.rs"): Found =
      val row = text.linesIterator.toVector(line)
      val column = Iterator.iterate(row.indexOf(word))(i => row.indexOf(word, i + 1)).drop(nth).next() + offset
      Navigator(List(RustLanguage)).find(root.resolve(file), text, TextPosition(line, column)).get.get(30, TimeUnit.SECONDS)

   private def where(definitions: Vector[Definition], root: Path): Vector[(String, Int, Int)] =
      definitions.map(d => (root.relativize(d.file).toString, d.range.start.line, d.range.start.column))

   project.test("a type goes to its struct in the module named by the use"): root =>
      assertEquals(where(find(root, 0, "Circle"), root), Vector(("src/geometry/shapes.rs", 0, 11)))

   project.test("a qualified call goes to the method of that type, not to a free function with the same name"): root =>
      assertEquals(where(find(root, 5, "new"), root), Vector(("src/geometry/shapes.rs", 5, 11)))

   project.test("a method without a known type is found by its name"): root =>
      assertEquals(where(find(root, 6, "area", nth = 1), root), Vector(("src/geometry/shapes.rs", 9, 11)))

   project.test("a local goes to the nearest binding before it that is still in scope"): root =>
      assertEquals(where(find(root, 8, "area"), root), Vector(("src/main.rs", 7, 8)))
      assertEquals(where(find(root, 7, "area", nth = 1), root), Vector(("src/main.rs", 6, 8)))

   project.test("parameters are locals of their function"): root =>
      assertEquals(where(find(root, 14, "circle"), root), Vector(("src/main.rs", 13, 10)))

   project.test("functions in the same file and fields are found"): root =>
      assertEquals(where(find(root, 10, "report"), root), Vector(("src/main.rs", 13, 3)))
      assertEquals(where(find(root, 14, "radius"), root), Vector(("src/geometry/shapes.rs", 1, 4)))

   project.test("a name the project does not define is looked up in the standard library"): root =>
      val began = System.nanoTime()
      val found = find(root, 8, "println")
      println(f"println found in ${(System.nanoTime() - began) / 1e9}%.1f s")

      assertEquals(found.map(_.name), Vector("println"))
      assert(found.head.library)
      assert(found.head.file.toString.endsWith("std/src/macros.rs"), found)

   project.test("a place without a name finds nothing"): root =>
      val found = Navigator(List(RustLanguage)).find(root.resolve("src/main.rs"), main, TextPosition(1, 0)).get
      assertEquals(found.get(30, TimeUnit.SECONDS).name, None)

   test("hints come from the path before the name and from the import of that path, not from its neighbours"):
      val text = "use std::collections::{HashMap, HashSet};\nuse std::fmt;\nfn f() { let m = HashMap::new(); }\n"
      assertEquals(RustSymbols.hints(text, "new", TextPosition(2, 26)).toSet, Set("HashMap", "std", "collections"))
      assert(Set("std", "fmt").subsetOf(RustSymbols.hints(text, "fmt", TextPosition(1, 9)).toSet))

   project.test("names bound inside nested patterns are locals"): root =>
      def local(line: Int, word: String, nth: Int = 0, offset: Int = 0) = where(findIn(root, patterns, line, word, nth, offset).definitions, root)

      assertEquals(local(6, "last"), Vector(("src/main.rs", 5, 20)))
      assertEquals(local(6, "first"), Vector(("src/main.rs", 5, 9)))
      assertEquals(local(7, "head"), Vector(("src/main.rs", 6, 14)))
      assertEquals(local(7, "tail"), Vector(("src/main.rs", 6, 21)))
      assertEquals(local(7, "| a", offset = 2), Vector(("src/main.rs", 7, 37)))
      assertEquals(local(10, "value", nth = 1), Vector(("src/main.rs", 10, 8)))
      assertEquals(local(16, "=> v", offset = 3), Vector(("src/main.rs", 16, 59)))
      assertEquals(local(14, "{ left", offset = 2), Vector(("src/main.rs", 14, 11)))

   project.test("generic and const parameters are locals of their item"): root =>
      def local(line: Int, word: String, offset: Int = 0) = where(findIn(root, patterns, line, word, offset = offset).definitions, root)

      assertEquals(local(4, "Option<T>", offset = 7), Vector(("src/main.rs", 4, 9)))
      assertEquals(local(9, "N =="), Vector(("src/main.rs", 4, 24)))
      assertEquals(local(1, "left: T", offset = 6), Vector(("src/main.rs", 1, 12)))

   project.test("a capitalized name in a pattern is not a binding"): root =>
      val found = findIn(root, patterns, 16, "None").definitions
      assert(found.nonEmpty && found.forall(_.kind != "local"), found)

   project.test("attribute names go to macros only, the arguments of attributes other than derive and the underscore have nothing to go to"): root =>
      assertEquals(findIn(root, patterns, 3, "inline").definitions, Vector.empty)
      assert(findIn(root, patterns, 0, "derive").definitions.forall(_.kind == "macro"))
      assert(findIn(root, patterns, 0, "Debug").definitions.forall(_.kind == "macro"))
      assertEquals(findIn(root, patterns, 9, "_").name, None)
      assertEquals(findIn(root, patterns, 0, "Clone").name, Some("Clone"))

   project.test("the name of a definition goes to that definition only"): root =>
      assertEquals(where(findIn(root, patterns, 4, "split").definitions, root), Vector(("src/main.rs", 4, 3)))
      assertEquals(where(findIn(root, patterns, 1, "left").definitions, root), Vector(("src/main.rs", 1, 17)))

   project.test("a path names the module of the definition, so platform copies of std functions are left out"): root =>
      val forms = List(
         "fn main() { std::thread::sleep(d); }\n"                         -> 0,
         "use std::thread;\nfn main() { thread::sleep(d); }\n"           -> 1,
         "use std::{thread::sleep, time};\nfn main() { sleep(d); }\n"    -> 1,
      )

      forms.foreach: (text, line) =>
         val found = findIn(root, text, line, "sleep").definitions
         assertEquals(found.size, 1, found)
         assert(found.head.file.toString.endsWith("std/src/thread/functions.rs"), found)

   project.test("crates and modules go to their files"): root =>
      assertEquals(where(findIn(root, main, 0, "demo").definitions, root), Vector(("src/lib.rs", 0, 0)))
      assertEquals(where(findIn(root, main, 0, "geometry").definitions, root), Vector(("src/geometry/mod.rs", 0, 0)))
      assertEquals(where(findIn(root, main, 0, "shapes").definitions, root), Vector(("src/geometry/shapes.rs", 0, 0)))
      assertEquals(where(findIn(root, "pub mod shapes;\n", 0, "shapes", file = "src/geometry/mod.rs").definitions, root), Vector(("src/geometry/shapes.rs", 0, 0)))

   project.test("a file knows its crate and module"): root =>
      assertEquals(RustSymbols.module(root.resolve("src/geometry/shapes.rs")), Some(Module("shapes", List("demo", "geometry", "shapes"))))
      assertEquals(RustSymbols.module(root.resolve("src/geometry/mod.rs")), Some(Module("geometry", List("demo", "geometry"))))
      assertEquals(RustSymbols.module(root.resolve("src/lib.rs")), Some(Module("demo", List("demo"))))

   test("use declarations are read with groups, self and renames"):
      val text = "use std::{io::{self, Read as R}, thread::sleep};\nuse crate::a::*;\n"
      assertEquals(Imports.of(text).map(i => i.name -> i.path), List("io" -> List("std", "io"), "R" -> List("std", "io", "Read"), "sleep" -> List("std", "thread", "sleep")))

   project.test("a method goes to the type of the value it is called on"): root =>
      def owner(line: Int, word: String, nth: Int = 0) =
         findIn(root, typed, line, word, nth).definitions.map(definition => (definition.container, definition.range.start.line))

      assertEquals(owner(11, "submit"), Vector((Some("Queue"), 4)))
      assertEquals(owner(12, "submit"), Vector((Some("Queue"), 4)))
      assertEquals(owner(14, "submit"), Vector((Some("Other"), 6)))
      assertEquals(owner(15, "submit"), Vector((Some("Device"), 5)))
      assertEquals(owner(17, "submit"), Vector((Some("Other"), 6)))
      assertEquals(owner(19, "submit"), Vector((Some("Device"), 5)))
      assertEquals(owner(20, "submit"), Vector((Some("Other"), 6)))
      assertEquals(owner(6, "submit", nth = 1), Vector((Some("Other"), 6)))
      assertEquals(owner(8, "run"), Vector((Some("Runner"), 3)))

   project.test("types flow through tuple fields, iterator chains, closure parameters and Deref"): root =>
      def owner(line: Int, word: String, nth: Int = 0) =
         findIn(root, chained, line, word, nth).definitions.map(_.container)

      assertEquals(owner(8, "submit"), Vector(Some("Queue")))
      assertEquals(owner(8, "submit", nth = 1), Vector(Some("Other")))
      assertEquals(owner(11, "scale"), Vector(Some("Other")))
      assertEquals(owner(11, "submit"), Vector(Some("Other")))
      assertEquals(owner(12, "submit"), Vector(Some("Other")))
      assertEquals(owner(14, "submit"), Vector(Some("Queue")))
      assertEquals(owner(16, "submit"), Vector(Some("Other")))
      assertEquals(owner(18, "submit"), Vector(Some("Other")))

   test("declared types are read through references, smart pointers and generics"):
      assertEquals(Ty.parse("&'a mut Box<Device>"), Some(Ty("Device", Nil)))
      assertEquals(Ty.parse("Result<Arc<Mutex<Queue>>, Error>").map(_.inner), Some(Some(Ty("Mutex", List(Ty("Queue", Nil))))))
      assertEquals(Ty.parse("&[wgpu::Buffer]").flatMap(_.element), Some(Ty("Buffer", Nil)))
      assertEquals(Ty.parse("(u8, u8)"), Some(Ty("()", List(Ty("u8", Nil), Ty("u8", Nil)))))

   test("of several versions of a crate only the one the project uses is indexed, otherwise the newest"):
      def crate(name: String, version: String, direct: Boolean = false) = Crate(name, version, Path.of(s"/r/$name-$version"), direct)

      val crates = List(
         crate("glam", "0.30.10"), crate("glam", "0.33.2", direct = true), crate("glam", "0.31.1"),
         crate("rand", "0.8.5"), crate("rand", "0.9.10"), crate("rand", "0.9.2"),
         crate("log", "0.4.20"),
      )

      assertEquals(Crate.newest(crates).map(c => s"${c.name}-${c.version}"), List("glam-0.33.2", "rand-0.9.10", "log-0.4.20"))

   test("a library type is found where other crates can reach it, not in a private module or as an associated type of an impl"):
      val root = Files.createTempDirectory("xide-visibility").toRealPath()

      try
         val lib = root.resolve("lib")
         Files.createDirectories(lib.resolve("src/f32"))
         Files.createDirectories(lib.resolve("src/swizzles"))
         Files.writeString(lib.resolve("Cargo.toml"), "[package]\nname = \"geom\"\n")
         Files.writeString(lib.resolve("src/lib.rs"), "mod deref;\nmod swizzles;\npub mod f32;\npub use self::f32::*;\npub use swizzles::{Swizzles};\n")
         Files.writeString(lib.resolve("src/deref.rs"), "pub struct Point<T> { pub x: T }\n")
         Files.writeString(lib.resolve("src/f32/mod.rs"), "mod point;\npub use point::*;\n")
         Files.writeString(lib.resolve("src/f32/point.rs"), "pub struct Point { pub x: f32 }\npub struct Other;\n")
         Files.writeString(lib.resolve("src/swizzles/mod.rs"), "pub trait Swizzles { type Point; }\nimpl Swizzles for Other { type Point = Other; }\n")

         assert(RustSymbols.hidden(lib.resolve("src/deref.rs")))
         assert(!RustSymbols.hidden(lib.resolve("src/f32/point.rs")))
         assert(!RustSymbols.hidden(lib.resolve("src/swizzles/mod.rs")))

         val core = Path.of(sys.process.Process(Seq("rustc", "--print", "sysroot")).!!.trim, "lib/rustlib/src/rust/library/core/src")
         assert(!RustSymbols.hidden(core.resolve("iter/traits/iterator.rs")), "re-exported from a nested group")

         val app = root.resolve("app")
         Files.createDirectories(app.resolve("src"))
         Files.writeString(app.resolve("Cargo.toml"), "[package]\nname = \"app\"\n\n[dependencies]\ngeom = { path = \"../lib\" }\n")
         val main = "use geom::Point;\nfn main(p: Point) {}\n"
         Files.writeString(app.resolve("src/main.rs"), main)

         val found = findIn(app, main, 1, "Point").definitions
         assertEquals(found.map(d => lib.relativize(d.file).toString -> d.range.start.line), Vector("src/f32/point.rs" -> 0))
      finally
         TempDirs.delete(root)
