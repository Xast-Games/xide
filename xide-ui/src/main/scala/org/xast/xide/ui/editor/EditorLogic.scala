package org.xast.xide.ui.editor

import org.xast.xide.ui.editor.EditorAction.*
import org.xast.xide.core.utils.*

type Effectful[T] = (T, List[Effect])

object Effectful:

   def pure[T](value: T): Effectful[T] = (value, List.empty)

enum Effect:
   case CopyToClipboard(text: String)
   case RequestPaste
   case TextChanged
   case UpdateEditorStatus(currentChar: Int, currentLine: Int)
   case RequestFocus
   case RestartCaretBlink
   case RepaintAll

object EditorLogic:

   def update(
      pieceTable: MutablePieceTable,
      model: EditorModel,
      metrics: EditorStyleMetrics,
      action: EditorAction,
      now: Long,
   ): Effectful[EditorModel] =
      val (next, effects) = action match
         case Undo => undo(pieceTable, model, metrics)
         case Redo => redo(pieceTable, model, metrics)
         case _ => updateAndRecord(pieceTable, model, metrics, action, now)

      if next.state.caret.position != model.state.caret.position then
         val pos = next.state.caret.position
         (
            next.copy(state = next.state.mapCaretVisible(_ => true)),
            effects ++ List(Effect.RestartCaretBlink, Effect.UpdateEditorStatus(pos.col + 1, pos.line + 1)),
         )
      else
         (next, effects)

   private def updateAndRecord(
      pieceTable: MutablePieceTable,
      model: EditorModel,
      metrics: EditorStyleMetrics,
      action: EditorAction,
      now: Long,
   ): Effectful[EditorModel] =
      val prev = model.state
      val (next, effects) = updateAction(pieceTable, prev, metrics, action)

      val edits = pieceTable.drainEdits()

      val history = 
         if edits.isEmpty then 
            model.history
         else 
            EditorHistory(
               undo = pushHistory(pieceTable, model.history.undo, HistoryEntry(edits, prev, next, now)),
               redo = Nil,
            )

      (EditorModel(next, history), effects)

   def updateAction(
      pieceTable: MutablePieceTable,
      state: EditorState,
      metrics: EditorStyleMetrics,
      action: EditorAction,
   ): Effectful[EditorState] = action match
      case TypeChar(c) =>
         changing(pieceTable)(state |> typeChar(pieceTable, c) |> ensureCaretVisible(metrics, pieceTable.lineCount))

      case Backspace => 
         val newState = state
            |> whenElse(_.selection.nonEmpty, deleteSelection(pieceTable), backspace(metrics, pieceTable))
            |> ensureCaretVisible(metrics, pieceTable.lineCount)

         (newState, List(Effect.TextChanged))

      case DeleteWordLeft =>
         changing(pieceTable)(state
            |> when(_.selection.isEmpty, moveCaret(true, moveWordLeft(pieceTable)))
            |> deleteSelection(pieceTable)
            |> ensureCaretVisible(metrics, pieceTable.lineCount))

      case DeleteWordRight =>
         changing(pieceTable)(state
            |> when(_.selection.isEmpty, moveCaret(true, moveWordRight(pieceTable)))
            |> deleteSelection(pieceTable)
            |> ensureCaretVisible(metrics, pieceTable.lineCount))

      case Indent =>
         val newState =
            if state.selection.nonEmpty && state.selection.start.line != state.selection.end.line then
               state |> shiftLines(pieceTable, outward = true)
            else
               state
                  |> when(_.selection.nonEmpty, deleteSelection(pieceTable))
                  |> (current => insertText(pieceTable, metrics, Typing.tabStop(current.caret.position.col, current.indentUnit))(current))

         changing(pieceTable)(newState |> ensureCaretVisible(metrics, pieceTable.lineCount))

      case Outdent =>
         changing(pieceTable)(state |> shiftLines(pieceTable, outward = false) |> ensureCaretVisible(metrics, pieceTable.lineCount))

      case ToggleComment =>
         changing(pieceTable)(state |> toggleComment(pieceTable))

      case MoveWordLeft(shift) =>
         Effectful.pure(state |> moveCaret(shift, moveWordLeft(pieceTable)) |> ensureCaretVisible(metrics, pieceTable.lineCount))

      case MoveWordRight(shift) =>
         Effectful.pure(state |> moveCaret(shift, moveWordRight(pieceTable)) |> ensureCaretVisible(metrics, pieceTable.lineCount))

      case DocumentStart(shift) =>
         Effectful.pure(state |> moveCaret(shift, _.mapCaret(_.moveTo(0, 0).mapDesiredColumn(_ => None))) |> ensureCaretVisible(metrics, pieceTable.lineCount))

      case DocumentEnd(shift) =>
         val last = pieceTable.lineCount - 1
         Effectful.pure(state |> moveCaret(shift, _.mapCaret(_.moveTo(last, lineLength(pieceTable, last)).mapDesiredColumn(_ => None))) |> ensureCaretVisible(metrics, pieceTable.lineCount))

      case Delete =>
         val newState = state
            |> whenElse(_.selection.nonEmpty, deleteSelection(pieceTable), deleteForward(metrics, pieceTable))
            |> ensureCaretVisible(metrics, pieceTable.lineCount)

         (newState, List(Effect.TextChanged))

      case Enter =>
         val newState = state
            |> when(_.selection.nonEmpty, deleteSelection(pieceTable))
            |> newlineIndented(pieceTable, metrics)
            |> ensureCaretVisible(metrics, pieceTable.lineCount)

         (newState, List(Effect.TextChanged))
      
      case MoveLeft(shift) => 
         val newState = state
            |> moveCaret(shift, moveCaretLeft(pieceTable))
            |> ensureCaretVisible(metrics, pieceTable.lineCount)

         Effectful.pure(newState)

      case MoveRight(shift) => 
         val newState = state
            |> moveCaret(shift, moveCaretRight(pieceTable))
            |> ensureCaretVisible(metrics, pieceTable.lineCount)

         Effectful.pure(newState)

      case MoveDown(shift) =>
         val newState = state
            |> moveCaret(shift, moveCaretVertical(pieceTable, 1))
            |> ensureCaretVisible(metrics, pieceTable.lineCount)

         Effectful.pure(newState)

      case MoveUp(shift) =>
         val newState = state
            |> moveCaret(shift, moveCaretVertical(pieceTable, -1))
            |> ensureCaretVisible(metrics, pieceTable.lineCount)

         Effectful.pure(newState)

      case PressHome(shift) =>
         val newState = state
            |> moveCaret(shift, moveCaretHome(pieceTable))
            |> ensureCaretVisible(metrics, pieceTable.lineCount)

         Effectful.pure(newState)

      case PressEnd(shift) =>
         val newState = state
            |> moveCaret(shift, moveCaretEnd(pieceTable))
            |> ensureCaretVisible(metrics, pieceTable.lineCount)

         Effectful.pure(newState)

      case SelectAll =>
         val newState = state
            |> selectAllLines(pieceTable)
            |> ensureCaretVisible(metrics, pieceTable.lineCount)

         Effectful.pure(newState)

      case Copy => 
         val text = state |> getSelectedText(pieceTable)

         (state, List(Effect.CopyToClipboard(text)))

      case Cut =>
         if state.selection.nonEmpty then
            val text = state |> getSelectedText(pieceTable)
            val newState = state
               |> deleteSelection(pieceTable)
               |> ensureCaretVisible(metrics, pieceTable.lineCount)

            (
               newState, 
               List(Effect.TextChanged, Effect.CopyToClipboard(text)),
            )
         else
            Effectful.pure(state)

      case RequestPaste => 
         (state, List(Effect.RequestPaste))

      case Paste(pastedText) =>
         val newState = state
            |> when(_.selection.nonEmpty, deleteSelection(pieceTable))
            |> insertText(pieceTable, metrics, pastedText)

         (
            newState, 
            List(Effect.TextChanged),
         )

      case Replace(line, from, to, text, imported) =>
         val replaced = state.copy(caret = state.caret.moveTo(line, to), selection = Selection(Position(line, from), Position(line, to)))
            |> deleteSelection(pieceTable)
            |> insertText(pieceTable, metrics, text)

         val newState = imported.fold(replaced): (at, lines) =>
            pieceTable.insert(lines, toPiecePos(Position(at, 0)))
            val caret = replaced.caret.position
            val moved = Position(caret.line + (if at <= caret.line then lines.count(_ == '\n') else 0), caret.col)
            replaced.copy(caret = replaced.caret.moveTo(moved.line, moved.col), selection = Selection.reset(Caret(moved)))

         (newState |> ensureCaretVisible(metrics, pieceTable.lineCount), List(Effect.TextChanged))

      case ReplaceAll(edits) =>
         val sorted = edits.sortBy((start, _, _) => (start.line, start.col))

         sorted.reverse.foreach: (start, end, text) =>
            pieceTable.deleteRange(toPiecePos(start), toPiecePos(end))
            if text.nonEmpty then pieceTable.insert(text, toPiecePos(start))

         val caret = sorted.headOption.fold(state.caret.position)((start, _, text) => endOf(start, text))
         val newState = state.copy(caret = state.caret.moveTo(caret.line, caret.col), selection = Selection.reset(Caret(caret)))
            |> ensureCaretVisible(metrics, pieceTable.lineCount)

         changing(pieceTable)(newState)

      case MousePressed(x, y, shift, clicks) =>
         if scrollbarVisible(metrics, pieceTable.lineCount) && isOverScrollbar(metrics, x) then
            val newState = state |> beginScrollbarDrag(metrics, pieceTable.lineCount, y)

            (newState, List(Effect.RequestFocus))    
         else if clicks >= 2 && !shift then
            val clicked = state |> pointToPiecePos(pieceTable, metrics, x, y)
            val unit = if clicks == 2 then SelectUnit.Word else SelectUnit.Line
            val (start, end) = unitAt(pieceTable, unit, Position(clicked.line, clicked.ch))

            val newState = state.copy(
               caret = state.caret.moveTo(end.line, end.col).mapDesiredColumn(_ => None),
               selection = Selection(start, end),
               draggingSelection = true,
               selectUnit = unit,
               selectOrigin = Some(start -> end),
            ) |> ensureCaretVisible(metrics, pieceTable.lineCount)

            (newState, List(Effect.RequestFocus))
         else
            val clicked = state |> pointToPiecePos(pieceTable, metrics, x, y)

            val newState = 
               state
                  |> moveCaret(shift, _.mapCaret(_.moveTo(clicked.line, clicked.ch).mapDesiredColumn(_ => None)))
                  |> (_.copy(draggingSelection = true, selectUnit = SelectUnit.Char, selectOrigin = None))
                  |> ensureCaretVisible(metrics, pieceTable.lineCount)

            (
               newState,
               List(Effect.RequestFocus)
            )

      case MouseReleased(x: Int, y: Int) =>
         Effectful.pure(state.copy(
            draggingScrollbar = false,
            draggingSelection = false,
            hoveringThumb = isOverThumb(metrics, pieceTable.lineCount, x, y)(state),
         ))

      case MouseMoved(x: Int, y: Int) =>
         val nowHovering = isOverThumb(metrics, pieceTable.lineCount, x, y)(state)
         val newState = state
            |> when(_.hoveringThumb != nowHovering, s => s.mapHoveringThumb(_ => nowHovering))

         Effectful.pure(newState)

      case MouseExited =>
         Effectful.pure(state.copy(hoveringThumb = false))

      case MouseDragged(x: Int, y: Int) =>
         if state.draggingScrollbar then
            val lineHeight = metrics.fontMetrics.getHeight()
            val contentHeight = pieceTable.lineCount * lineHeight
            val trackHeight = metrics.size.height
            val maxScrollY = Math.max(0, contentHeight - trackHeight)

            if maxScrollY != 0 then
               val thumbHeight = EditorStyleMetrics.computeThumbHeight(trackHeight, contentHeight)
               val maxThumbY = Math.max(1, trackHeight - thumbHeight)
               val deltaY = y - state.scroll.dragStartY
               val deltaScroll = (deltaY.toLong * maxScrollY / maxThumbY).toInt
               val newState = state
                  |> setScrollY(metrics, pieceTable.lineCount, state.scroll.dragStartScrollY + deltaScroll)

               Effectful.pure(newState)
            else
               Effectful.pure(state)

         else if state.draggingSelection then
            val pos = state |> pointToPiecePos(pieceTable, metrics, x, y)

            val newState = (state.selectUnit, state.selectOrigin) match
               case (SelectUnit.Word | SelectUnit.Line, Some((originStart, originEnd))) =>
                  val (start, end) = unitAt(pieceTable, state.selectUnit, Position(pos.line, pos.ch))
                  val (anchor, active) = if start < originStart then (originEnd, start) else (originStart, end)

                  state.copy(caret = state.caret.moveTo(active.line, active.col), selection = Selection(anchor, active))
                     |> ensureCaretVisible(metrics, pieceTable.lineCount)

               case _ =>
                  state
                     |> (_.mapCaret(_.moveTo(pos.line, pos.ch)))
                     |> selectToCaret
                     |> ensureCaretVisible(metrics, pieceTable.lineCount)

            Effectful.pure(newState)

         else
            Effectful.pure(state)

      case GoTo(line, ch) =>
         val target = Math.max(0, Math.min(line, pieceTable.lineCount - 1))
         val column = Math.max(0, Math.min(ch, lineLength(pieceTable, target)))
         val top = target * metrics.fontMetrics.getHeight()
         val visible = top >= state.scroll.y && top + metrics.fontMetrics.getHeight() <= state.scroll.y + metrics.size.height

         val newState = state
            |> moveCaret(false, _.mapCaret(_.moveTo(target, column).mapDesiredColumn(_ => None)))
            |> unless(_ => visible, setScrollY(metrics, pieceTable.lineCount, top - metrics.size.height / 3))

         (newState, List(Effect.RequestFocus, Effect.RestartCaretBlink))

      case Scroll(lines) =>
         val lineHeight = metrics.fontMetrics.getHeight()
         val newState = state |> setScrollY(
            metrics,
            pieceTable.lineCount,
            state.scroll.y + lines * lineHeight * EditorStyleMetrics.scrollLinesPerNotch,
         )
         
         Effectful.pure(newState)

      case Undo | Redo => Effectful.pure(state)

      case BlinkCaret => Effectful.pure(state.mapCaretVisible(!_))

   def undo(
      pieceTable: MutablePieceTable,
      model: EditorModel,
      metrics: EditorStyleMetrics,
   ): Effectful[EditorModel] = model.history.undo match
      case entry :: rest =>
         pieceTable.withoutRecording(entry.edits.reverseIterator.foreach(applyInverse(pieceTable)))

         val state = model.state |> restoreFrom(entry.before, pieceTable, metrics)
         val history = EditorHistory(rest, entry :: model.history.redo)

         (EditorModel(state, history), List(Effect.TextChanged, Effect.RepaintAll))

      case Nil => Effectful.pure(model)

   def redo(
      pieceTable: MutablePieceTable,
      model: EditorModel,
      metrics: EditorStyleMetrics,
   ): Effectful[EditorModel] = model.history.redo match
      case entry :: rest =>
         pieceTable.withoutRecording(entry.edits.foreach(applyForward(pieceTable)))

         val state = model.state |> restoreFrom(entry.after, pieceTable, metrics)
         val history = EditorHistory(entry :: model.history.undo, rest)

         (EditorModel(state, history), List(Effect.TextChanged, Effect.RepaintAll))

      case Nil => Effectful.pure(model)

   def restoreFrom(
      snapshot: EditorState,
      pieceTable: MutablePieceTable,
      metrics: EditorStyleMetrics,
   )(state: EditorState): EditorState =
      state.copy(
         caret = snapshot.caret,
         selection = snapshot.selection,
         scroll = state.scroll.mapY(clampScrollY(metrics, pieceTable.lineCount)),
         gutterWidth = updatedGutterWidth(metrics, pieceTable.lineCount),
      ) |> ensureCaretVisible(metrics, pieceTable.lineCount)

   def applyForward(pieceTable: MutablePieceTable)(edit: Edit): Unit = edit match
      case Edit.Insert(at, addStart, length) =>
         pieceTable.insert(pieceTable.addedText(addStart, length), toPiecePos(at))

      case Edit.Delete(from, text) =>
         pieceTable.deleteRange(toPiecePos(from), toPiecePos(endOf(from, text)))

   def applyInverse(pieceTable: MutablePieceTable)(edit: Edit): Unit = edit match
      case Edit.Insert(at, addStart, length) =>
         val text = pieceTable.addedText(addStart, length)
         pieceTable.deleteRange(toPiecePos(at), toPiecePos(endOf(at, text)))

      case Edit.Delete(from, text) =>
         pieceTable.insert(text, toPiecePos(from))

   def pushHistory(
      pieceTable: MutablePieceTable,
      stack: List[HistoryEntry],
      entry: HistoryEntry,
   ): List[HistoryEntry] = stack match
      case last :: rest if entry.time - last.time < EditorHistory.groupTimeoutMs && entry.edits.size == 1 =>
         mergeEdits(pieceTable, last.edits.last, entry.edits.head) match
            case Some(merged) =>
               last.copy(edits = last.edits.init :+ merged, after = entry.after, time = entry.time) :: rest
            case None =>
               (entry :: stack).take(EditorHistory.maxDepth)

      case _ => 
         (entry :: stack).take(EditorHistory.maxDepth)

   def mergeEdits(pieceTable: MutablePieceTable, prev: Edit, next: Edit): Option[Edit] = 
      (prev, next) match
         case (Edit.Insert(at1, start1, len1), Edit.Insert(at2, start2, len2)) =>
            val prevText = pieceTable.addedText(start1, len1)
            val nextText = pieceTable.addedText(start2, len2)
            val contiguous = start2 == start1 + len1 && at2 == endOf(at1, prevText)
            val wordBoundary = prevText.last.isWhitespace && !nextText.head.isWhitespace

            if contiguous && !nextText.contains('\n') && !prevText.contains('\n') && !wordBoundary then
               Some(Edit.Insert(at1, start1, len1 + len2))
            else 
               None

         case (Edit.Delete(from1, text1), Edit.Delete(from2, text2)) 
            if !text1.contains('\n') && !text2.contains('\n') =>
            if endOf(from2, text2) == from1 then
               Some(Edit.Delete(from2, text2 + text1))
            else if from2 == from1 then
               Some(Edit.Delete(from1, text1 + text2))
            else 
               None

         case _ => None

   def endOf(start: Position, text: String): Position =
      val newlines = text.count(_ == '\n')

      if newlines == 0 then 
         Position(start.line, start.col + text.length)
      else 
         Position(start.line + newlines, text.length - text.lastIndexOf('\n') - 1)

   def toPiecePos(position: Position): PiecePos =
      PiecePos(position.line, position.col)

   def beginScrollbarDrag(
      metrics: EditorStyleMetrics,
      lineCount: Int,
      clickY: Int,
   )(state: EditorState): EditorState =
      val lineHeight = metrics.fontMetrics.getHeight()
      val contentHeight = lineCount * lineHeight
      val trackHeight = metrics.size.height
      val (thumbY, thumbHeight) = EditorStyleMetrics.thumbSpan(trackHeight, contentHeight, state.scroll.y)
      val maxThumbY = Math.max(1, trackHeight - thumbHeight)
      val maxScrollY = Math.max(0, contentHeight - trackHeight)
      val desiredThumbY = Math.max(0, Math.min(maxThumbY, clickY - thumbHeight / 2))
      val onThumb = clickY >= thumbY && clickY < thumbY + thumbHeight
      val scrolled =
         if onThumb then state
         else state |> setScrollY(metrics, lineCount, (desiredThumbY.toLong * maxScrollY / maxThumbY).toInt)

      scrolled.copy(
         draggingScrollbar = true,
         hoveringThumb = true,
         scroll = scrolled.scroll.copy(
            dragStartY = clickY, 
            dragStartScrollY = scrolled.scroll.y,
         ),
      )

   def setScrollY(
      metrics: EditorStyleMetrics,
      lineCount: Int,
      value: Int,
   )(state: EditorState): EditorState = 
      state.mapScroll(_.mapY(_ => clampScrollY(metrics, lineCount)(value)))

   def isOverScrollbar(metrics: EditorStyleMetrics, x: Int): Boolean = 
      x >= metrics.size.width - EditorStyleMetrics.scrollbarWidth

   def isOverThumb(metrics: EditorStyleMetrics, lineCount: Int, x: Int, y: Int)(state: EditorState): Boolean =
      scrollbarVisible(metrics, lineCount) && isOverScrollbar(metrics, x) && {
         val contentHeight = lineCount * metrics.fontMetrics.getHeight()
         val (thumbY, thumbHeight) = EditorStyleMetrics.thumbSpan(metrics.size.height, contentHeight, state.scroll.y)
         y >= thumbY && y < thumbY + thumbHeight
      }

   def scrollbarVisible(metrics: EditorStyleMetrics, lineCount: Int): Boolean =
      lineCount * metrics.fontMetrics.getHeight() > metrics.size.height

   def pointToPiecePos(
      pieceTable: MutablePieceTable,
      metrics: EditorStyleMetrics,
      x: Int, 
      y: Int,
   )(state: EditorState): PiecePos = 
      val charWidth = metrics.fontMetrics.charWidth('W')
      val lineHeight = metrics.fontMetrics.getHeight()

      val adjustedX = x - state.gutterWidth
      val adjustedY = y + state.scroll.y

      val line = Math.max(0, Math.min(adjustedY / lineHeight, pieceTable.lineCount - 1))
      val rawCh = Math.max(0, (adjustedX + 5) / charWidth)
      val lineLength = 
         if line < pieceTable.lineCount then 
            pieceTable.lines(line).length 
         else 
            0
      val ch = Math.max(0, Math.min(rawCh, lineLength))

      PiecePos(line, ch)

   def insertText(
      pieceTable: MutablePieceTable, 
      metrics: EditorStyleMetrics,
      text: String,
   )(state: EditorState): EditorState = 
      text.foldLeft(state) { (state, c) =>
         if c == '\n' then 
            state |> insertNewline(pieceTable, metrics)
         else if c != '\r' then 
            state |> insertChar(pieceTable, c)
         else
            state
      }

   def selectAllLines(pieceTable: MutablePieceTable)(state: EditorState): EditorState = 
      val lastLine = pieceTable.lineCount - 1
      state.copy(
         selection = Selection(Position.zero, Position(lastLine, lineLength(pieceTable, lastLine))),
         caret = state.caret.moveTo(lastLine, lineLength(pieceTable, lastLine)),
      ) 

   def getSelectedText(pieceTable: MutablePieceTable)(state: EditorState): String =
      val start = state.selection.start
      val end = state.selection.end

      if start.line == end.line then
         return pieceTable.lines(start.line).substring(start.col, end.col)

      var sb = new StringBuilder()
         .append(pieceTable.lines(start.line).substring(start.col))
         .append('\n')

      for (line <- start.line + 1 until end.line) {
         sb = sb.append(pieceTable.lines(line)).append('\n')
      }

      sb.append(pieceTable.lines(end.line).substring(0, end.col))
      sb.toString()


   def moveCaretHome(pieceTable: MutablePieceTable)(state: EditorState): EditorState = 
      val line = state.caret.position.line
      val first = Typing.leading(pieceTable.lines(line)).length

      state.mapCaret(_.copy(
         position = Position(line, if state.caret.position.col == first then 0 else first),
         desiredColumn = None,
      ))

   def moveWordLeft(pieceTable: MutablePieceTable)(state: EditorState): EditorState =
      val Position(line, col) = state.caret.position

      val target =
         if col == 0 && line > 0 then Position(line - 1, lineLength(pieceTable, line - 1))
         else Position(line, Typing.wordLeft(pieceTable.lines(line), col))

      state.mapCaret(_.moveTo(target.line, target.col).mapDesiredColumn(_ => None))

   def moveWordRight(pieceTable: MutablePieceTable)(state: EditorState): EditorState =
      val Position(line, col) = state.caret.position

      val target =
         if col == lineLength(pieceTable, line) && line < pieceTable.lineCount - 1 then Position(line + 1, 0)
         else Position(line, Typing.wordRight(pieceTable.lines(line), col))

      state.mapCaret(_.moveTo(target.line, target.col).mapDesiredColumn(_ => None))

   def unitAt(pieceTable: MutablePieceTable, unit: SelectUnit, at: Position): (Position, Position) = unit match
      case SelectUnit.Line =>
         val end = if at.line < pieceTable.lineCount - 1 then Position(at.line + 1, 0) else Position(at.line, lineLength(pieceTable, at.line))
         (Position(at.line, 0), end)

      case _ =>
         val (start, end) = Typing.wordRange(pieceTable.lines(at.line), at.col)
         (Position(at.line, start), Position(at.line, end))

   def changing(pieceTable: MutablePieceTable)(state: EditorState): Effectful[EditorState] =
      (state, if pieceTable.hasPendingEdits then List(Effect.TextChanged) else Nil)

   def typeChar(pieceTable: MutablePieceTable, c: Char)(state: EditorState): EditorState =
      val Position(row, col) = state.caret.position
      val line = pieceTable.lines(row)
      val before = line.take(col)
      val next = line.lift(col)
      val prev = line.lift(col - 1)

      def pair(closer: Char): EditorState =
         val opened = state |> insertChar(pieceTable, c)
         pieceTable.insert(closer.toString, PiecePos(row, col + 1))
         opened

      if state.selection.nonEmpty then
         Typing.pairs.get(c) match
            case Some(closer) => state |> wrapSelection(pieceTable, c, closer)
            case None => state |> deleteSelection(pieceTable) |> insertChar(pieceTable, c)
      else
         c match
            case _ if Typing.closers(c) && next.contains(c) =>
               state |> moveCaretRight(pieceTable)

            case '"' if next.contains('"') && Typing.insideString(before) =>
               state |> moveCaretRight(pieceTable)

            case '"' if !Typing.insideString(before) && !prev.exists(char => Character.isJavaIdentifierPart(char) || char == '\\' || char == '\'') && Typing.closesAfter(next) =>
               pair('"')

            case '"' =>
               state |> insertChar(pieceTable, c)

            case _ if Typing.pairs.contains(c) && Typing.closesAfter(next) =>
               pair(Typing.pairs(c))

            case '}' if before.forall(_.isWhitespace) =>
               val indent = Typing.openingIndent(pieceTable.lines, row, col).getOrElse(before)
               if before.nonEmpty then pieceTable.deleteRange(PiecePos(row, 0), PiecePos(row, col))
               if indent.nonEmpty then pieceTable.insert(indent, PiecePos(row, 0))
               state.mapCaret(_.moveTo(row, indent.length)) |> insertChar(pieceTable, c)

            case _ =>
               state |> insertChar(pieceTable, c)

   def wrapSelection(pieceTable: MutablePieceTable, opener: Char, closer: Char)(state: EditorState): EditorState =
      val start = state.selection.start
      val end = state.selection.end
      pieceTable.insert(closer.toString, toPiecePos(end))
      pieceTable.insert(opener.toString, toPiecePos(start))

      val shiftedStart = Position(start.line, start.col + 1)
      val shiftedEnd = if end.line == start.line then Position(end.line, end.col + 1) else end
      val backwards = state.selection.active < state.selection.anchor

      state.copy(
         selection = if backwards then Selection(shiftedEnd, shiftedStart) else Selection(shiftedStart, shiftedEnd),
         caret = state.caret.copy(position = if backwards then shiftedStart else shiftedEnd),
      )

   def backspace(metrics: EditorStyleMetrics, pieceTable: MutablePieceTable)(state: EditorState): EditorState =
      val Position(row, col) = state.caret.position
      val line = pieceTable.lines(row)
      val before = line.take(col)

      (line.lift(col - 1), line.lift(col)) match
         case (Some(opener), Some(closer)) if Typing.pairs.get(opener).contains(closer) =>
            pieceTable.delete(PiecePos(row, col + 1))
            state |> deleteBackward(metrics, pieceTable)

         case (Some(' '), _) if state.indentUnit != "\t" && before.forall(_ == ' ') =>
            val width = (col - 1) % state.indentUnit.length + 1
            pieceTable.deleteRange(PiecePos(row, col - width), PiecePos(row, col))
            state.mapCaret(_.moveTo(row, col - width))

         case _ =>
            state |> deleteBackward(metrics, pieceTable)

   def newlineIndented(pieceTable: MutablePieceTable, metrics: EditorStyleMetrics)(state: EditorState): EditorState =
      val Position(row, col) = state.caret.position
      val line = pieceTable.lines(row)
      val before = line.take(col)
      val after = line.drop(col)
      val indent = Typing.leading(before)

      (Typing.opensBlock(before), after.trim.headOption.exists(Typing.closers)) match
         case (true, true) =>
            val inner = state |> insertText(pieceTable, metrics, "\n" + indent + state.indentUnit)
            insertText(pieceTable, metrics, "\n" + indent)(inner).copy(caret = inner.caret)

         case (true, false) =>
            state |> insertText(pieceTable, metrics, "\n" + indent + state.indentUnit)

         case (false, _) =>
            state |> insertText(pieceTable, metrics, "\n" + indent)

   def touchedLines(state: EditorState): Range =
      val start = state.selection.start
      val end = state.selection.end
      if state.selection.isEmpty then start.line to start.line
      else start.line to (if end.col == 0 && end.line > start.line then end.line - 1 else end.line)

   def shiftLines(pieceTable: MutablePieceTable, outward: Boolean)(state: EditorState): EditorState =
      val shifts = touchedLines(state).flatMap: row =>
         val line = pieceTable.lines(row)

         if outward then
            Option.when(line.nonEmpty):
               pieceTable.insert(state.indentUnit, PiecePos(row, 0))
               row -> (0, state.indentUnit.length)
         else
            val width = Typing.outdent(line, state.indentUnit)
            Option.when(width > 0):
               pieceTable.deleteRange(PiecePos(row, 0), PiecePos(row, width))
               row -> (0, -width)

      state |> movePositions(shifts.toMap)

   def toggleComment(pieceTable: MutablePieceTable)(state: EditorState): EditorState =
      state.lineComment.fold(state): prefix =>
         val rows = touchedLines(state).filter(row => pieceTable.lines(row).trim.nonEmpty)

         if rows.isEmpty then state
         else
            val commented = rows.forall(row => pieceTable.lines(row).trim.startsWith(prefix))
            val column = rows.map(row => Typing.leading(pieceTable.lines(row)).length).min

            val shifts = rows.map: row =>
               val line = pieceTable.lines(row)

               if commented then
                  val at = line.indexOf(prefix)
                  val width = prefix.length + (if line.lift(at + prefix.length).contains(' ') then 1 else 0)
                  pieceTable.deleteRange(PiecePos(row, at), PiecePos(row, at + width))
                  row -> (at, -width)
               else
                  pieceTable.insert(prefix + " ", PiecePos(row, column))
                  row -> (column, prefix.length + 1)

            state |> movePositions(shifts.toMap)

   private def movePositions(shifts: Map[Int, (Int, Int)])(state: EditorState): EditorState =
      def moved(position: Position): Position =
         shifts.get(position.line).fold(position): (from, delta) =>
            if position.col < from then position
            else Position(position.line, Math.max(from, position.col + delta))

      state.copy(
         caret = state.caret.copy(position = moved(state.caret.position)),
         selection = Selection(moved(state.selection.anchor), moved(state.selection.active)),
      )

   def moveCaretEnd(pieceTable: MutablePieceTable)(state: EditorState): EditorState = 
      state.mapCaret(_.copy(
         position = Position(state.caret.position.line, lineLength(pieceTable, state.caret.position.line)),
         desiredColumn = None,
      ))

   def moveCaretVertical(
      pieceTable: MutablePieceTable, 
      deltaLine: Int,
   )(state: EditorState): EditorState =
      val targetLine = Math.max(0, Math.min(pieceTable.lineCount - 1, state.caret.position.line + deltaLine))
      val column = 
         if state.caret.checkDesiredColumn(col => col >= 0) then 
            state.caret.desiredColumn.get
         else 
            state.caret.position.col

      val clampedColumn = Math.min(column, lineLength(pieceTable, targetLine))

      state.mapCaret(_.copy(
         position = Position(targetLine, clampedColumn),
         desiredColumn = Some(column),
      ))

   def moveCaretRight(pieceTable: MutablePieceTable)(state: EditorState): EditorState = 
      val x = state.caret.position.col
      val y = state.caret.position.line
      val moved = 
         if x < lineLength(pieceTable, y) then
            state.mapCaret(_.moveTo(y, x + 1))
         else if y < pieceTable.lineCount - 1 then
            state.mapCaret(_.moveTo(y + 1, 0))
         else 
            state

      moved.mapCaret(_.mapDesiredColumn(_ => None))

   def moveCaretLeft(pieceTable: MutablePieceTable)(state: EditorState): EditorState = 
      val x = state.caret.position.col
      val y = state.caret.position.line
      val moved = 
         if x > 0 then
            state.mapCaret(_.moveTo(y, x - 1))
         else if y > 0 then
            state.mapCaret(_.moveTo(y - 1, lineLength(pieceTable, y - 1)))
         else
            state

      moved.mapCaret(_.mapDesiredColumn(_ => None))

   def lineLength(pieceTable: MutablePieceTable, line: Int): Int =
      if line >= 0 && line < pieceTable.lineCount then 
         pieceTable.lines(line).length
      else 
         0

   def moveCaret(shift: Boolean, move: EditorState => EditorState)(state: EditorState): EditorState =
      if shift then state
         |> beginSelectionIfNeeded
         |> move
         |> selectToCaret
      else state
         |> move
         |> resetSelection

   def selectToCaret(state: EditorState): EditorState =
      state.mapSelection(_.mapActive(_ => state.caret.position))

   def beginSelectionIfNeeded(state: EditorState): EditorState =
      state |> when(_.selection.isEmpty, resetSelection)

   def resetSelection(state: EditorState): EditorState =
      state.mapSelection(_ => Selection.reset(state.caret))

   def insertNewline(
      pieceTable: MutablePieceTable, 
      metrics: EditorStyleMetrics,
   )(state: EditorState): EditorState = 
      val x = state.caret.position.col
      val y = state.caret.position.line

      pieceTable.insert("\n", new PiecePos(y, x))

      state.copy(
         scroll = state.scroll.mapY(clampScrollY(metrics, pieceTable.lineCount)),
         caret = state.caret.moveTo(y + 1, 0),
         gutterWidth = updatedGutterWidth(metrics, pieceTable.lineCount),
      )

   def deleteForward(
      metrics: EditorStyleMetrics, 
      pieceTable: MutablePieceTable,
   )(state: EditorState): EditorState =
      val x = state.caret.position.col
      val y = state.caret.position.line
      val lineLength = pieceTable.lines(y).length
      val lastLineIndex = pieceTable.lineCount - 1

      if x < lineLength then
         pieceTable.delete(new PiecePos(y, x + 1))
         state
      else if y < lastLineIndex then
         pieceTable.delete(new PiecePos(y + 1, 0))
         state.copy(
            scroll = state.scroll.mapY(clampScrollY(metrics, pieceTable.lineCount)),
            gutterWidth = updatedGutterWidth(metrics, pieceTable.lineCount),
         )
      else
         state

   def deleteBackward(
      metrics: EditorStyleMetrics, 
      pieceTable: MutablePieceTable,
   )(state: EditorState): EditorState =
      val x = state.caret.position.col
      val y = state.caret.position.line
      val prevLineLengthBeforeMerge = 
         if y > 0 then 
            pieceTable.lines(y - 1).length 
         else 
            0

      pieceTable.delete(new PiecePos(y, x))

      if x > 0 then
         state.mapCaret(_.moveTo(y, x - 1))
      else if y > 0 then
         state.copy(
            gutterWidth = updatedGutterWidth(metrics, pieceTable.lineCount),
            scroll = state.scroll.mapY(clampScrollY(metrics, pieceTable.lineCount)),
            caret = state.caret.moveTo(y - 1, prevLineLengthBeforeMerge),
         )
      else
         state

   def deleteSelection(pieceTable: MutablePieceTable)(state: EditorState): EditorState =
      if state.selection.isEmpty then 
         state
      else
         val start = state.selection.start
         val end = state.selection.end

         pieceTable.deleteRange(
            new PiecePos(start.line, start.col),
            new PiecePos(end.line, end.col)
         )

         val newCaret = state.caret.moveTo(start.line, start.col)

         state.copy(
            caret = newCaret,
            selection = Selection.reset(newCaret),
         )

   def insertChar(
      pieceTable: MutablePieceTable,
      ch: Char,
   )(state: EditorState): EditorState =
      val x = state.caret.position.col
      val y = state.caret.position.line

      pieceTable.insert(String.valueOf(ch), new PiecePos(y, x))
      state.mapCaret(_.moveTo(y, x + 1))

   def ensureCaretVisible(
      metrics: EditorStyleMetrics,
      lineCount: Int,
   )(state: EditorState): EditorState =
      val lineHeight = metrics.fontMetrics.getHeight()
      val caretTop = state.caret.position.line * lineHeight
      val caretBottom = caretTop + lineHeight

      val scrolled = 
         if caretTop < state.scroll.y then
            state.mapScroll(_.mapY(_ => caretTop))
         else if caretBottom > state.scroll.y + metrics.size.height then
            state.mapScroll(_.mapY(_ => caretBottom - metrics.size.height))
         else
            state

      scrolled.mapScroll(_.mapY(clampScrollY(metrics, lineCount)))

   def clampScrollY(metrics: EditorStyleMetrics, lineCount: Int)(y: Int): Int =
      val lineHeight = metrics.fontMetrics.getHeight()
      val maxScrollY = Math.max(0, lineCount * lineHeight - metrics.size.height)
      
      Math.max(0, Math.min(y, maxScrollY))

   def updatedGutterWidth(metrics: EditorStyleMetrics, lineCount: Int): Int =
      val digits = Math.max(2, String.valueOf(lineCount).length)
      EditorStyleMetrics.gutterPadding + digits * metrics.fontMetrics.charWidth('0') + EditorStyleMetrics.gutterRightMargin
