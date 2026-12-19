package org.xast.xide.rust_file_plugin

import java.nio.file.{Files, Path}

import org.xast.xide.core.diagnostic.{Diagnostic, Severity, TextPosition, TextRange}

class CargoCheckTest extends munit.FunSuite:

   private val project = FunFixture[Path](
      setup = _ =>
         val root = Files.createTempDirectory("xide-cargo")
         Files.createDirectories(root.resolve("app/src"))
         Files.writeString(root.resolve("Cargo.toml"), "[workspace]\nmembers = [\"app\"]\n")
         Files.writeString(root.resolve("app/Cargo.toml"), "[package]\nname = \"app\"\n")
         Files.writeString(root.resolve("app/src/main.rs"), "fn main() {}\n")
         root,
      teardown = root =>
         Files.walk(root).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete),
   )

   private def span(file: String, line: Int, column: Int, endLine: Int, endColumn: Int, label: String = "null", expansion: String = "null") =
      s"""{"file_name":"$file","is_primary":true,"line_start":$line,"column_start":$column,"line_end":$endLine,"column_end":$endColumn,"label":$label,"expansion":$expansion}"""

   private def message(level: String, text: String, spans: String*) =
      s"""{"reason":"compiler-message","message":{"level":"$level","message":"$text","spans":[${spans.mkString(",")}]}}"""

   project.test("compiler messages become diagnostics of their files, once"): root =>
      val main = root.resolve("app/src/main.rs")
      val error = message("error", "mismatched types", span("app/src/main.rs", 7, 21, 7, 34, "\"expected `i32`, found `f64`\""))
      val warning = message("warning", "unused variable: `x`", span("app/src/main.rs", 2, 9, 2, 10))

      val output = List(
         """{"reason":"compiler-artifact","target":{}}""",
         "warning: not json",
         error,
         warning,
         error,
         message("failure-note", "For more information about this error, try `rustc --explain E0308`."),
         message("error", "aborting due to 1 previous error"),
         """{"reason":"build-finished","success":false}""",
      ).mkString("\n")

      assertEquals(
         CargoCheck.parse(output, root),
         Map(main -> Vector(
            Diagnostic(TextRange(TextPosition(6, 20), TextPosition(6, 33)), Severity.Error, "mismatched types: expected `i32`, found `f64`"),
            Diagnostic(TextRange(TextPosition(1, 8), TextPosition(1, 9)), Severity.Warning, "unused variable: `x`"),
         )),
      )

   project.test("a problem inside a foreign macro is shown where the macro is called"): root =>
      val call = span("app/src/main.rs", 1, 13, 1, 25)
      val inside = span("/rustc/abc/library/core/src/macros/mod.rs", 10, 1, 10, 5, expansion = s"""{"span":$call}""")

      val found = CargoCheck.parse(message("error", "cannot find value", inside), root)

      assertEquals(found.keySet, Set(root.resolve("app/src/main.rs")))
      assertEquals(found.values.head.head.range.start, TextPosition(0, 12))

   project.test("a member is checked from its workspace, a lone package from itself"): root =>
      assertEquals(CargoCheck.root(root.resolve("app")), root)

      Files.writeString(root.resolve("Cargo.toml"), "[package]\nname = \"lone\"\n")
      assertEquals(CargoCheck.root(root.resolve("app")), root.resolve("app"))
