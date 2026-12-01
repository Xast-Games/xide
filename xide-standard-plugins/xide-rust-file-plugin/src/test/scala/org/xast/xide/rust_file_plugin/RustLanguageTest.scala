package org.xast.xide.rust_file_plugin

import java.nio.file.Path

import org.xast.xide.ui.syntax.{SyntaxHighlighter, SyntaxLanguage, SyntaxTheme}

class RustLanguageTest extends munit.FunSuite:

   test("claims .rs files only"):
      assert(RustLanguage.claims(Path.of("src/main.rs")))
      assert(!RustLanguage.claims(Path.of("Cargo.toml")))

   test("the grammar loads and colors Rust code"):
      val language = SyntaxLanguage.of(RustLanguage).getOrElse(fail("the grammar did not load"))
      val theme = SyntaxTheme.dark
      val highlighter = SyntaxHighlighter(language, theme)

      try
         highlighter.reparse("// hi\nfn main() {\n    let s = \"текст\"; println!(\"{s}\");\n}")
         val highlights = highlighter.highlights(0, 4)

         assertEquals(highlights(0).map(h => (h.from, h.until, h.color)), Vector((0, 5, theme.colors("comment"))))
         assertEquals(highlights(1).take(2).map(h => (h.from, h.until, h.color)), Vector((0, 2, theme.colors("keyword")), (3, 7, theme.colors("function"))))

         val line = highlights(2).map(h => (h.from, h.until, h.color))
         assert(line.contains((12, 19, theme.colors("string"))), line)
         assert(line.contains((21, 29, theme.colors("function.macro"))), line)
      finally
         highlighter.close()
