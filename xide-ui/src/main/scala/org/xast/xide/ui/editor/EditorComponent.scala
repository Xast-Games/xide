package org.xast.xide.ui.editor

import java.awt.{Cursor, Font, Graphics2D, Rectangle, Toolkit}
import java.awt.datatransfer.{StringSelection, DataFlavor}
import java.awt.event.MouseEvent
import javax.swing.{JComponent, Timer, ToolTipManager}

import org.xast.xide.core.diagnostic.{Diagnostic, TextPosition, TextRange}
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.|>
import org.xast.xide.ui.editor.*
import org.xast.xide.ui.syntax.{Change, Lines, SyntaxDocument}

import scala.swing.Component
import scala.swing.event.UIElementResized
   
class EditorComponent(
   val content: String,
   val editorStatus: EditorStatus,
   val onTextChange: () => Unit,
   val syntax: Option[SyntaxDocument] = None,
) extends Component:

   override lazy val peer: JComponent = new JComponent with SuperMixin:
      override def getToolTipText(event: MouseEvent): String = diagnosticAt(event.getX, event.getY)

   private val pieceTable: MutablePieceTable = 
      new MutablePieceTable(content)

   private var metrics: EditorStyleMetrics = 
      EditorStyleMetrics.initial(this)

   private var model: EditorModel = EditorModel(
      state = EditorState.initial |> refreshMetrics,
      history = EditorHistory(),
   )

   private var diagnostics: Map[String, Vector[Diagnostic]] = Map.empty
   private var text: String = getContent

   private val caretBlinkTimer: Timer = 
      new Timer(EditorStyleMetrics.caretBlinkIntervalMs, _ => dispatch(EditorAction.BlinkCaret))

   focusable = true
   ToolTipManager.sharedInstance().registerComponent(peer)
   cursor = Cursor.getPredefinedCursor(Cursor.TEXT_CURSOR)

   listenTo(
      mouse.clicks, 
      mouse.moves, 
      mouse.wheel, 
      keys, 
      this,
   )

   // Swing adapter reactions (mouse, keyboard)
   reactions += EditorSwingAdapter.toAction.andThen(dispatch)

   // Component-wise reactions
   reactions += {
      case UIElementResized(_) =>
         model = model.copy(state = model.state.mapScroll(_.mapY(EditorLogic.clampScrollY(metrics, pieceTable.lineCount))))
         metrics = metrics.copy(size = this.size)
         repaintFull()
   }

   caretBlinkTimer.setInitialDelay(EditorStyleMetrics.caretBlinkIntervalMs)
   caretBlinkTimer.start()
   syntax.foreach: syntax =>
      syntax.onChange(() => showDiagnostics(EditorComponent.syntaxSource, syntax.diagnostics))
      syntax.update(getContent)

   def dispose(): Unit =
      caretBlinkTimer.stop()
      syntax.foreach(_.close())

   def showDiagnostics(source: String, found: Vector[Diagnostic]): Unit =
      diagnostics = diagnostics.updated(source, found)
      repaintFull()

   def getContent: String =
      pieceTable.lines.mkString("\n")

   def dispatch(action: EditorAction): Unit =
      val prev = model
      val prevLineCount = pieceTable.lineCount
      val (next, effects) = EditorLogic.update(pieceTable, prev, metrics, action, System.currentTimeMillis())
      model = next

      if effects.contains(Effect.RepaintAll) then
         repaintFull()
      else
         repaintDiff(prev.state, next.state, prevLineCount, effects.contains(Effect.TextChanged))

      effects.foreach(runEffect)

   def runEffect(effect: Effect): Unit = effect match
      case Effect.CopyToClipboard(text: String) =>
         try
            Toolkit.getDefaultToolkit()
               .getSystemClipboard()
               .setContents(new StringSelection(text), null)
         catch
            case e: Exception =>
               Log.error("Selection copy failed: " + e)

      case Effect.RequestPaste => 
         try
            val text = Toolkit.getDefaultToolkit()
               .getSystemClipboard()
               .getData(DataFlavor.stringFlavor)
               .asInstanceOf[String]

            dispatch(EditorAction.Paste(text))
         catch
            case e: Exception =>
               Log.error("Paste failed: " + e)

      case Effect.TextChanged =>
         val next = getContent
         shiftDiagnostics(next)
         syntax.foreach(_.update(next))
         onTextChange()

      case Effect.UpdateEditorStatus(currentChar, currentLine) =>
         editorStatus.setCurrentChar(currentChar)
         editorStatus.setCurrentLine(currentLine)

      case Effect.RequestFocus => requestFocus()

      case Effect.RestartCaretBlink => caretBlinkTimer.restart()

      case Effect.RepaintAll => () // handled in dispatch

   def repaintDiff(
      prev: EditorState,
      next: EditorState,
      prevLineCount: Int,
      textChanged: Boolean,
   ): Unit = EditorRepaint.diff(
         prev, 
         next, 
         metrics, 
         prevLineCount, 
         pieceTable.lineCount, 
         textChanged
      ) match
         case Some(RepaintAmount.All) => 
            repaintFull()

         case Some(RepaintAmount.Rects(rects)) => 
            rects.foreach(repaintRect)

         case _ => {}

   def refreshMetrics(state: EditorState): EditorState =
      state.copy(
         scroll = state.scroll.mapY(EditorLogic.clampScrollY(metrics, pieceTable.lineCount)),
         gutterWidth = EditorLogic.updatedGutterWidth(metrics, pieceTable.lineCount),
      )

   def repaintRect(rect: Rectangle): Unit =
      peer.repaint(rect.x, rect.y, rect.width, rect.height)

   def repaintFull(): Unit =
      repaint()

   override def paint(g: Graphics2D): Unit = 
      super.paint(g)

      EditorRenderer.paint(g, pieceTable, model.state, metrics, syntax, diagnostics.values.flatten)

   private def shiftDiagnostics(next: String): Unit =
      val external = diagnostics.filter((source, found) => source != EditorComponent.syntaxSource && found.nonEmpty)

      if external.nonEmpty then
         Change.between(text, next).foreach: change =>
            val before = Lines.of(text)
            val after = Lines.of(next)

            def moved(position: TextPosition): TextPosition =
               val offset = change.shift(before.offset(position.line, position.column))
               val line = after.line(offset)
               TextPosition(line, offset - after.start(line))

            diagnostics ++= external.map((source, found) =>
               source -> found.map(d => d.copy(range = TextRange(moved(d.range.start), moved(d.range.end))))
            )

      text = next

   private def diagnosticAt(x: Int, y: Int): String =
      val at = EditorLogic.pointToPiecePos(pieceTable, metrics, x, y)(model.state)
      val position = TextPosition(at.line, at.ch)
      val messages = diagnostics.values.flatten.filter(_.range.contains(position)).map(_.message)

      if messages.isEmpty then null else messages.mkString("; ")

   override def font_=(f: Font): Unit = 
      peer.setFont(f)

      metrics = metrics.copy(fontMetrics = peer.getFontMetrics(font))
      model = model.copy(state = model.state |> refreshMetrics)

object EditorComponent:

   val syntaxSource: String = "syntax"
