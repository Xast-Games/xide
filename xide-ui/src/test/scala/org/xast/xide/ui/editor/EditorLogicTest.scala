package org.xast.xide.ui.editor

import java.awt.Dimension
import java.awt.image.BufferedImage

import org.xast.xide.ui.editor.EditorAction as A
import org.xast.xide.ui.utils.{XideStyle, XideTheme}

class EditorLogicTest extends munit.FunSuite:

   private val style = XideStyle.defaultStyle(XideTheme.sosumi)
   private val font = style.codeFont.deriveFont(20f)
   private val fontMetrics = BufferedImage(1, 1, BufferedImage.TYPE_INT_RGB).createGraphics().getFontMetrics(font)
   private val metrics = EditorStyleMetrics(fontMetrics, font, java.awt.Color.WHITE, java.awt.Color.BLACK, style, Dimension(1200, 800))

   private final class Doc(marked: String, comment: Option[String] = Some("//")):
      private val at = marked.indexOf('|')
      private val text = marked.replace("|", "")
      val table = MutablePieceTable(text)
      private val line = text.take(at).count(_ == '\n')
      private val column = at - (text.lastIndexOf('\n', at - 1) + 1)
      private val caret = Caret(Position(line, column))

      var model: EditorModel = EditorModel(
         EditorState.initial.copy(caret = caret, selection = Selection.reset(caret), indentUnit = Typing.indentUnit(table.lines), lineComment = comment),
         EditorHistory(),
      )

      def select(anchor: Position, active: Position): Doc =
         model = model.copy(state = model.state.copy(selection = Selection(anchor, active), caret = Caret(active)))
         this

      def run(actions: A*): Doc =
         actions.foreach: action =>
            model = EditorLogic.update(table, model, metrics, action, System.currentTimeMillis())._1
         this

      def typed(text: String): Doc =
         run(text.map(A.TypeChar(_))*)

      def shown: String =
         val position = model.state.caret.position
         table.lines.zipWithIndex.map((line, i) => if i == position.line then line.patch(position.col, "|", 0) else line).mkString("\n")

      def selected: String =
         EditorLogic.getSelectedText(table)(model.state)

   private def pointOf(line: Int, column: Int): (Int, Int) =
      (EditorStyleMetrics.defaultGutterWidth + column * fontMetrics.charWidth('W') + 2, line * fontMetrics.getHeight + 2)

   test("Enter keeps the indentation of the line and indents once more after an opening bracket"):
      assertEquals(Doc("    let x = 1;|").run(A.Enter).shown, "    let x = 1;\n    |")
      assertEquals(Doc("    if x {|").run(A.Enter).shown, "    if x {\n        |")
      assertEquals(Doc("fn f() {|}").run(A.Enter).shown, "fn f() {\n    |\n}")
      assertEquals(Doc("call(|)").run(A.Enter).shown, "call(\n    |\n)")

   test("brackets and quotes close themselves and are typed over"):
      assertEquals(Doc("f|").typed("(").shown, "f(|)")
      assertEquals(Doc("f|").typed("(x)").shown, "f(x)|")
      assertEquals(Doc("let s = |;").typed("\"ab\"").shown, "let s = \"ab\"|;")
      assertEquals(Doc("|abc").typed("(").shown, "(|abc")
      assertEquals(Doc("it|").typed("\"").shown, "it\"|")
      assertEquals(Doc("f(|)").typed(")").shown, "f()|")

   test("Backspace between a pair removes both, and in the indentation removes one level"):
      assertEquals(Doc("f(|)").run(A.Backspace).shown, "f|")
      assertEquals(Doc("        |x").run(A.Backspace).shown, "    |x")
      assertEquals(Doc("      |x").run(A.Backspace).shown, "    |x")

   test("a closing brace on an empty line lines up with its opening brace"):
      assertEquals(Doc("fn f() {\n    if x {\n        y();\n        |").typed("}").shown, "fn f() {\n    if x {\n        y();\n    }|")
      assertEquals(Doc("fn f() {\n    x();\n    |").typed("}").shown, "fn f() {\n    x();\n}|")

   test("a selection is wrapped in brackets and quotes"):
      val doc = Doc("let |x = y;").select(Position(0, 8), Position(0, 9)).typed("(")
      assertEquals(doc.shown, "let x = (y|);")
      assertEquals(doc.selected, "y")

   test("Tab goes to the next tab stop and indents selected lines, Shift+Tab takes one level away"):
      assertEquals(Doc("ab|").run(A.Indent).shown, "ab  |")
      assertEquals(Doc("|x").run(A.Indent).shown, "    |x")

      val lines = Doc("|a\n\nb\nc").select(Position(0, 0), Position(3, 0)).run(A.Indent)
      assertEquals(lines.table.lines.mkString("\n"), "    a\n\n    b\nc")
      val _ = lines.run(A.Outdent)
      assertEquals(lines.table.lines.mkString("\n"), "a\n\nb\nc")
      assertEquals(Doc("fn f() {\n    a();\n        x|").run(A.Outdent).shown, "fn f() {\n    a();\n    x|")

   test("Ctrl+/ comments the lines at their common indentation and uncomments them back"):
      val doc = Doc("fn f() {\n    |a();\n        b();\n}").select(Position(1, 0), Position(2, 12)).run(A.ToggleComment)
      assertEquals(doc.table.lines.mkString("\n"), "fn f() {\n    // a();\n    //     b();\n}")
      val _ = doc.run(A.ToggleComment)
      assertEquals(doc.table.lines.mkString("\n"), "fn f() {\n    a();\n        b();\n}")

   test("a double click selects the word, a triple click the line, and dragging extends by the same unit"):
      val (x, y) = pointOf(0, 6)
      val word = Doc("|let value = other_name;").run(A.MousePressed(x, y, shift = false, clicks = 2))
      assertEquals(word.selected, "value")

      val (toX, toY) = pointOf(0, 15)
      val _ = word.run(A.MouseDragged(toX, toY))
      assertEquals(word.selected, "value = other_name")

      val line = Doc("|first\nsecond\nthird").run(A.MousePressed(pointOf(1, 2)._1, pointOf(1, 2)._2, shift = false, clicks = 3))
      assertEquals(line.selected, "second\n")
      val _ = line.run(A.MouseDragged(pointOf(2, 1)._1, pointOf(2, 1)._2))
      assertEquals(line.selected, "second\nthird")

   test("Ctrl+arrows jump over words, Ctrl+Backspace deletes one, Home goes to the code first"):
      assertEquals(Doc("let value|.field").run(A.MoveWordLeft(false)).shown, "let |value.field")
      assertEquals(Doc("let |value.field").run(A.MoveWordRight(false)).shown, "let value|.field")
      assertEquals(Doc("let value = |x").run(A.DeleteWordLeft).shown, "let value |x")
      assertEquals(Doc("    let x|").run(A.PressHome(false)).shown, "    |let x")
      assertEquals(Doc("    |let x").run(A.PressHome(false)).shown, "|    let x")

   test("one undo takes back an auto-closed pair"):
      assertEquals(Doc("f|").typed("(").run(A.Undo).shown, "f|")

   test("a completion with an import adds the use line, keeps the caret after the name, and undoes in one step"):
      val doc = Doc("use a::B;\n\nfn main() { Ci| }").run(A.Replace(2, 12, 14, "Circle", Some((1, "use shapes::Circle;\n"))))
      assertEquals(doc.shown, "use a::B;\nuse shapes::Circle;\n\nfn main() { Circle| }")
      assertEquals(doc.run(A.Undo).shown.replace("|", ""), "use a::B;\n\nfn main() { Ci }")

   test("the indentation unit is read from the file"):
      assertEquals(Typing.indentUnit(List("a", "  b", "    c", "  d")), "  ")
      assertEquals(Typing.indentUnit(List("a", "    b", "        c")), "    ")
      assertEquals(Typing.indentUnit(List("a", "\tb", "\t\tc")), "\t")
      assertEquals(Typing.wordRange("let value = 1", 6), (4, 9))

   test("a click on the scrollbar track jumps there and drags from it, a click on the thumb only grabs it, and only the thumb is hovered"):
      val doc = Doc("|" + (1 to 400).map(i => s"line $i").mkString("\n"))
      val x = metrics.size.width - 4
      val contentHeight = doc.table.lineCount * fontMetrics.getHeight
      def thumb = EditorStyleMetrics.thumbSpan(metrics.size.height, contentHeight, doc.model.state.scroll.y)

      val _ = doc.run(A.MouseMoved(x, 600))
      assert(!doc.model.state.hoveringThumb)
      val _ = doc.run(A.MouseMoved(x, thumb._1 + 1))
      assert(doc.model.state.hoveringThumb)

      val _ = doc.run(A.MousePressed(x, 600, shift = false))
      val jumped = doc.model.state.scroll.y
      assert(jumped > 0)
      assert(thumb._1 <= 600 && 600 < thumb._1 + thumb._2)

      val _ = doc.run(A.MouseDragged(x, 610), A.MouseReleased(x, 610))
      assert(doc.model.state.scroll.y > jumped)
      assert(doc.model.state.hoveringThumb)

      val grabbed = doc.model.state.scroll.y
      val _ = doc.run(A.MousePressed(x, thumb._1 + 1, shift = false), A.MouseReleased(x, thumb._1 + 1), A.MouseExited)
      assertEquals(doc.model.state.scroll.y, grabbed)
      assert(!doc.model.state.hoveringThumb)
