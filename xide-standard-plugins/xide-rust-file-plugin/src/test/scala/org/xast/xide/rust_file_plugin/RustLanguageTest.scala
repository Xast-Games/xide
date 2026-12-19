package org.xast.xide.rust_file_plugin

import java.nio.file.Path
import java.util.concurrent.{CountDownLatch, TimeUnit}

import org.xast.xide.core.diagnostic.{Severity, TextPosition}
import org.xast.xide.ui.syntax.{SyntaxDocument, SyntaxLanguage, SyntaxTheme}

class RustLanguageTest extends munit.FunSuite:

   private val theme = SyntaxTheme.frutiger

   private def parsed(text: String, palette: SyntaxTheme = theme)(check: SyntaxDocument => Unit): Unit =
      val language = SyntaxLanguage.of(RustLanguage).getOrElse(fail("the grammar did not load"))
      val document = SyntaxDocument(language, palette)

      try
         update(document, text)
         check(document)
      finally
         document.close()

   private def update(document: SyntaxDocument, text: String): Unit =
      val done = CountDownLatch(1)
      document.onChange(() => done.countDown())
      document.update(text)
      assert(done.await(10, TimeUnit.SECONDS), "the text was not parsed")

   private def colors(document: SyntaxDocument, line: Int) =
      document.highlights(line, line + 1)(line).map(h => (h.from, h.until, h.color))

   test("claims .rs files only"):
      assert(RustLanguage.claims(Path.of("src/main.rs")))
      assert(!RustLanguage.claims(Path.of("Cargo.toml")))

   test("the grammar loads and colors Rust code"):
      parsed("// hi\nfn main() {\n    let s = \"текст\"; println!(\"{s}\");\n}"): document =>
         assertEquals(colors(document, 0), Vector((0, 5, theme.colors("comment"))))
         assertEquals(colors(document, 1).take(2), Vector((0, 2, theme.colors("keyword")), (3, 7, theme.colors("function"))))

         val line = colors(document, 2)
         assert(line.contains((12, 19, theme.colors("string"))), line)
         assert(line.contains((21, 29, theme.colors("function.macro"))), line)

   test("upper case names are constants, capitalized ones are not"):
      parsed("const ORIGIN: Pos = Pos::ZERO;\nlet x = Some(1);"): document =>
         assert(colors(document, 0).contains((6, 12, theme.colors("constant"))), colors(document, 0))
         assert(colors(document, 0).contains((25, 29, theme.colors("constant"))), colors(document, 0))
         assert(colors(document, 1).contains((8, 12, theme.colors("constructor"))), colors(document, 1))

   test("numbers and booleans have their own colors and fall back to constants where a theme has none"):
      val sosumi = SyntaxTheme.sosumi

      parsed("let x = (42, 1.5, true);", sosumi): document =>
         val line = colors(document, 0)
         assert(line.contains((9, 11, sosumi.colors("constant.numeric"))), line)
         assert(line.contains((13, 16, sosumi.colors("constant.numeric"))), line)
         assert(line.contains((18, 22, sosumi.colors("keyword"))), line)

      parsed("let x = (42, true);"): document =>
         val line = colors(document, 0)
         assert(line.contains((9, 11, theme.colors("constant"))), line)
         assert(line.contains((13, 17, theme.colors("constant"))), line)

   test("valid code has no syntax errors"):
      parsed("fn main() {\n    let x = 1;\n}\n"): document =>
         assertEquals(document.diagnostics, Vector())

   test("syntax errors point at the broken place and follow edits"):
      parsed("fn main() {\n    let x = 1\n    let y = 2;\n}\n"): document =>
         val errors = document.diagnostics
         assertEquals(errors.map(_.severity), Vector(Severity.Error))
         assertEquals(errors.head.range.start.line, 1)
         assert(errors.head.message.contains("Missing `;`"), errors.head.message)

         update(document, "fn main() {\n    let x = 1;\n    let y = 2;\n}\n")
         assertEquals(document.diagnostics, Vector())

         update(document, "fn main() {\n    let x = 1;\n    let y = ) 2;\n}\n")
         assertEquals(document.diagnostics.map(_.range.start), Vector(TextPosition(2, 12)))

   test("an error over several lines is underlined on its first line only"):
      parsed("fn main() {\n    let names = vec![1, 2]\n    for n in &names {\n        f(n);\n    }\n}\n"): document =>
         val errors = document.diagnostics
         assert(errors.nonEmpty)
         assert(errors.forall(error => error.range.start.line == error.range.end.line), errors)
         assertEquals(errors.head.range.start.line, 1)

