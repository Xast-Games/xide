package org.xast.xide.ui.editor

import java.awt.{AWTEvent, Color, Cursor, Font, Graphics2D, Point, Rectangle, Toolkit}
import java.awt.datatransfer.{StringSelection, DataFlavor}
import java.awt.event.{AWTEventListener, KeyEvent, MouseEvent}
import java.util.concurrent.CompletableFuture
import javax.swing.{JComponent, Popup, PopupFactory, SwingUtilities, Timer, ToolTipManager}

import org.xast.xide.core.diagnostic.{Diagnostic, TextPosition, TextRange}
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.{discard, |>}
import org.xast.xide.ui.editor.*
import org.xast.xide.ui.navigation.{Completer, Completion, Completions}
import org.xast.xide.ui.syntax.{Change, Lines, SyntaxDocument}

import scala.swing.{Action, Component, MenuItem, PopupMenu}
import scala.swing.event.{Event, FocusLost, Key, KeyPressed, MouseExited, MouseMoved, MousePressed, MouseWheelMoved, UIElementResized}
   
class EditorComponent(
   val content: String,
   val editorStatus: EditorStatus,
   val onTextChange: () => Unit,
   val syntax: Option[SyntaxDocument] = None,
   val goTo: TextPosition => Unit = _ => (),
   val link: TextPosition => Option[CompletableFuture[Option[TextRange]]] = _ => None,
   val complete: TextPosition => Option[CompletableFuture[Completions]] = _ => None,
   val lineComment: Option[String] = None,
) extends Component:

   override lazy val peer: JComponent = new JComponent with SuperMixin:
      override def getToolTipText(event: MouseEvent): String = diagnosticAt(event.getX, event.getY)

   private val pieceTable: MutablePieceTable = 
      new MutablePieceTable(content)

   private var metrics: EditorStyleMetrics = 
      EditorStyleMetrics.initial(this)

   private var model: EditorModel = EditorModel(
      state = EditorState.initial.copy(indentUnit = Typing.indentUnit(pieceTable.lines), lineComment = lineComment) |> refreshMetrics,
      history = EditorHistory(),
   )

   private var diagnostics: Map[String, Vector[Diagnostic]] = Map.empty
   private var text: String = getContent
   private var revealing: Option[TextPosition] = None
   private var waiting: Option[() => Unit] = None
   private var hinted: Option[Popup] = None
   private var pointer: Option[Point] = None
   private var linked: Option[TextRange] = None
   private var linking: Option[(TextPosition, CompletableFuture[Option[TextRange]])] = None
   private var links: Map[TextPosition, Option[TextRange]] = Map.empty

   private val completion: CompletionPopup = CompletionPopup(peer, accept)
   private var completing: Option[CompletableFuture[Completions]] = None
   private var offered: Option[Completions] = None
   private val completeDelay: Timer = new Timer(EditorComponent.completeDelayMs, _ => requestCompletion(explicitly = false))

   private val control: AWTEventListener = event =>
      event match
         case key: KeyEvent if key.getKeyCode == KeyEvent.VK_CONTROL && pointer.isDefined =>
            if key.getID == KeyEvent.KEY_PRESSED then updateLink()
            if key.getID == KeyEvent.KEY_RELEASED then clearLink()
         case _ => ()

   private val waitCursor: Timer = new Timer(EditorComponent.waitDelayMs, _ =>
      if waiting.isDefined then cursor = Cursor.getPredefinedCursor(Cursor.WAIT_CURSOR)
   )

   private val hideHint: Timer = new Timer(EditorComponent.hintMs, _ => clearHint())

   private val caretBlinkTimer: Timer = 
      new Timer(EditorStyleMetrics.caretBlinkIntervalMs, _ => dispatch(EditorAction.BlinkCaret))

   focusable = true
   peer.setFocusTraversalKeysEnabled(false)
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
   reactions += completionKeys.orElse(EditorSwingAdapter.toAction.andThen(dispatch))

   // Component-wise reactions
   reactions += {
      case UIElementResized(_) =>
         closeCompletion()
         model = model.copy(state = model.state.mapScroll(_.mapY(EditorLogic.clampScrollY(metrics, pieceTable.lineCount))))
         metrics = metrics.copy(size = this.size)
         repaintFull()
         revealing.filter(_ => size.height > 0).foreach(reveal)

      case e: KeyPressed if e.key == Key.Escape && waiting.isDefined =>
         e.consume()
         cancelWaiting()

      case e: MousePressed if e.clicks == 1 && (e.modifiers & Key.Modifier.Control) != 0 =>
         val at = EditorLogic.pointToPiecePos(pieceTable, metrics, e.point.x, e.point.y)(model.state)
         clearLink()
         goTo(TextPosition(at.line, at.ch))

      case e: MouseMoved =>
         pointer = Some(e.point)
         if (e.modifiers & Key.Modifier.Control) != 0 then updateLink() else clearLink()
         if waiting.isEmpty then restCursor()

      case _: MouseExited =>
         pointer = None
         clearLink()

      case _: MouseWheelMoved =>
         pointer.foreach(point => dispatch(EditorAction.MouseMoved(point.x, point.y)))

      case _: FocusLost =>
         closeCompletion()
   }

   waitCursor.setRepeats(false)
   completeDelay.setRepeats(false)
   Toolkit.getDefaultToolkit.addAWTEventListener(control, AWTEvent.KEY_EVENT_MASK)
   hideHint.setRepeats(false)

   caretBlinkTimer.setInitialDelay(EditorStyleMetrics.caretBlinkIntervalMs)
   caretBlinkTimer.start()
   syntax.foreach: syntax =>
      syntax.onChange(() => showDiagnostics(EditorComponent.syntaxSource, syntax.diagnostics))
      syntax.update(getContent)

   def dispose(): Unit =
      caretBlinkTimer.stop()
      waitCursor.stop()
      Toolkit.getDefaultToolkit.removeAWTEventListener(control)
      clearLink()
      closeCompletion()
      clearHint()
      syntax.foreach(_.close())

   def showDiagnostics(source: String, found: Vector[Diagnostic]): Unit =
      diagnostics = diagnostics.updated(source, found)
      repaintFull()

   def reveal(at: TextPosition): Unit =
      revealing = Option.when(metrics.size.height <= 0)(at)

      if revealing.isEmpty then
         dispatch(EditorAction.GoTo(at.line, at.column))

   def caret: TextPosition =
      TextPosition(model.state.caret.position.line, model.state.caret.position.col)

   def busy(cancel: () => Unit): Unit =
      cancelWaiting()
      waiting = Some(cancel)
      waitCursor.restart()

   def done(): Unit =
      waiting = None
      waitCursor.stop()
      restCursor()

   def completeNow(): Unit =
      completeDelay.stop()
      requestCompletion(explicitly = true)

   def hint(text: String): Unit =
      clearHint()

      val tip = peer.createToolTip()
      tip.setTipText(text)

      val at = caretPoint
      SwingUtilities.convertPointToScreen(at, peer)

      val popup = PopupFactory.getSharedInstance.getPopup(peer, tip, at.x, at.y)
      popup.show()
      hinted = Some(popup)
      hideHint.restart()

   def choose(items: Vector[(String, () => Unit)]): Unit =
      val menu = new PopupMenu:
         items.foreach((label, run) => contents += new MenuItem(Action(label)(run())))

      val at = caretPoint
      menu.show(this, at.x, at.y)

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
      followCompletion(action)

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
         cancelWaiting()
         clearHint()
         clearLink()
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

      EditorRenderer.paint(g, pieceTable, model.state, metrics, syntax, diagnostics.values.flatten, linked)

   private def completionKeys: PartialFunction[Event, Unit] =
      case e: KeyPressed if completion.visible && e.modifiers == 0 && EditorComponent.completionKeys(e.key) =>
         e.consume()

         e.key match
            case Key.Up       => completion.move(-1)
            case Key.Down     => completion.move(1)
            case Key.PageUp   => completion.move(-completion.page)
            case Key.PageDown => completion.move(completion.page)
            case Key.Escape   => closeCompletion()
            case _            => completion.selected.foreach(accept)

   private def followCompletion(action: EditorAction): Unit = action match
      case EditorAction.TypeChar(char) if Character.isJavaIdentifierPart(char) || char == '.' || char == ':' && charBefore(2).contains(':') =>
         refineCompletion()
         completeDelay.restart()

      case EditorAction.Backspace if completion.visible =>
         refineCompletion()
         if completion.visible then completeDelay.restart()

      case EditorAction.BlinkCaret | EditorAction.MouseMoved(_, _) | EditorAction.MouseExited | EditorAction.Replace(_, _, _, _, _) => ()

      case _ => closeCompletion()

   private def charBefore(distance: Int): Option[Char] =
      val position = model.state.caret.position
      pieceTable.lines(position.line).lift(position.col - distance)

   private def requestCompletion(explicitly: Boolean): Unit =
      complete(caret) match
         case None =>
            if explicitly then hint("Completion does not know this kind of file")

         case Some(future) =>
            completing.foreach(previous => discard(previous.cancel(false)))
            completing = Some(future)

            discard(future.whenComplete((found, error) => SwingUtilities.invokeLater(() =>
               if completing.contains(future) then
                  completing = None
                  Option(error).filterNot(_.isInstanceOf[java.util.concurrent.CancellationException]).foreach(e => Log.error("Completion failed", e))
                  Option(found).foreach(offer(_, explicitly))
            )))

   private def offer(found: Completions, explicitly: Boolean): Unit =
      offered = Some(found)
      refineCompletion()

      if explicitly && !completion.visible then hint("No suggestions")

   private def refineCompletion(): Unit =
      offered match
         case None => closeCompletion()
         case Some(found) =>
            val position = model.state.caret.position
            val line = pieceTable.lines(position.line)
            val typed = Option.when(position.line == found.start.line && position.col >= found.start.column && position.col <= line.length)(line.substring(found.start.column, position.col))

            typed.filter(_.forall(Character.isJavaIdentifierPart)) match
               case None => closeCompletion()
               case Some(prefix) =>
                  val items = found.items
                     .filter(item => Completer.score(prefix, item.name) > 0)
                     .sortBy(item => -Completer.score(prefix, item.name))

                  if items.isEmpty || items.size == 1 && items.head.name == prefix then completion.hide()
                  else completion.show(items, prefix, completionFont, completionBackground, completionAnchor(found.start))

   private def accept(item: Completion): Unit =
      offered.foreach: found =>
         val position = model.state.caret.position
         closeCompletion()
         val imported = item.imports.flatMap(found.importing(_, item.name, item.kind))
         dispatch(EditorAction.Replace(found.start.line, found.start.column, position.col, item.name, imported.map(edit => (edit.range.start.line, edit.text))))
         requestFocus()

   private def closeCompletion(): Unit =
      completeDelay.stop()
      completing.foreach(previous => discard(previous.cancel(false)))
      completing = None
      offered = None
      completion.hide()

   private def completionFont: Font =
      metrics.font.deriveFont(metrics.font.getSize2D * EditorComponent.completionScale)

   private def completionBackground: Color =
      val base = metrics.bgColor
      def lift(channel: Int) = channel + (255 - channel) * 6 / 100
      Color(lift(base.getRed), lift(base.getGreen), lift(base.getBlue))

   private def completionAnchor(start: TextPosition): Rectangle =
      val lineHeight = metrics.fontMetrics.getHeight()
      val glyph = peer.getFontMetrics(completionFont).stringWidth("{}") + 16
      val x = model.state.gutterWidth + start.column * metrics.fontMetrics.charWidth('W') - glyph
      Rectangle(x, start.line * lineHeight - model.state.scroll.y, 1, lineHeight)

   private def updateLink(): Unit =
      pointer.flatMap(hovered).flatMap(wordAt) match
         case None => clearLink()

         case Some(word) =>
            links.get(word) match
               case Some(range) =>
                  cancelLinking()
                  showLink(range)

               case None if linking.exists(_._1 == word) => ()

               case None =>
                  cancelLinking()
                  showLink(None)

                  link(word).foreach: future =>
                     linking = Some(word -> future)

                     discard(future.whenComplete((range, _) => SwingUtilities.invokeLater(() =>
                        if linking.exists(_._2 eq future) then
                           linking = None
                           val found = Option(range).flatten
                           links += word -> found
                           showLink(found)
                     )))

   private def wordAt(position: TextPosition): Option[TextPosition] =
      val line = pieceTable.lines(position.line)
      Option.when(position.column < line.length && Character.isJavaIdentifierPart(line(position.column)))(()).map: _ =>
         val start = Iterator.iterate(position.column)(_ - 1).takeWhile(i => i >= 0 && Character.isJavaIdentifierPart(line(i))).toSeq.last
         TextPosition(position.line, start)

   private def cancelLinking(): Unit =
      linking.foreach((_, previous) => discard(previous.cancel(false)))
      linking = None

   private def hovered(point: Point): Option[TextPosition] =
      val charWidth = metrics.fontMetrics.charWidth('W')
      val x = point.x - model.state.gutterWidth
      val line = (point.y + model.state.scroll.y) / metrics.fontMetrics.getHeight()
      val column = Math.floorDiv(x, charWidth)

      Option.when(x >= 0 && line < pieceTable.lineCount && column < pieceTable.lines(line).length)(TextPosition(line, column))

   private def showLink(range: Option[TextRange]): Unit =
      if range != linked then
         linked = range
         if waiting.isEmpty then restCursor()
         repaintFull()

   private def restCursor(): Unit =
      val kind =
         if linked.isDefined then Cursor.HAND_CURSOR
         else if pointer.exists(point => EditorLogic.isOverScrollbar(metrics, point.x)) then Cursor.DEFAULT_CURSOR
         else Cursor.TEXT_CURSOR

      if cursor.getType != kind then cursor = Cursor.getPredefinedCursor(kind)

   private def clearLink(): Unit =
      cancelLinking()
      links = Map.empty
      showLink(None)

   private def cancelWaiting(): Unit =
      waiting.foreach: cancel =>
         done()
         cancel()

   private def clearHint(): Unit =
      hideHint.stop()
      hinted.foreach(_.hide())
      hinted = None

   private def caretPoint: Point =
      val position = model.state.caret.position
      val lineHeight = metrics.fontMetrics.getHeight()

      Point(
         model.state.gutterWidth + position.col * metrics.fontMetrics.charWidth('W'),
         (position.line + 1) * lineHeight - model.state.scroll.y,
      )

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

   private val waitDelayMs = 150
   private val completeDelayMs = 30
   private val completionScale = 0.85f
   private val completionKeys = Set(Key.Up, Key.Down, Key.PageUp, Key.PageDown, Key.Enter, Key.Tab, Key.Escape)
   private val hintMs = 2500
