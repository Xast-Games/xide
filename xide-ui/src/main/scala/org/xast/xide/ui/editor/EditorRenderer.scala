package org.xast.xide.ui.editor

import java.awt.RenderingHints
import scala.swing.Graphics2D
import java.awt.Color
import java.awt.Rectangle

import org.xast.xide.core.diagnostic.{Diagnostic, Severity, TextRange}
import org.xast.xide.ui.syntax.{Highlight, SyntaxDocument}

object EditorRenderer:

   def paint(
      g: Graphics2D,
      pieceTable: MutablePieceTable,
      state: EditorState,
      metrics: EditorStyleMetrics,
      syntax: Option[SyntaxDocument],
      diagnostics: Iterable[Diagnostic],
      link: Option[TextRange],
   ): Unit =
      val width = metrics.size.width
      val height = metrics.size.height
      val lineHeight = metrics.fontMetrics.getHeight()
      val clip = Option(g.getClipBounds()).getOrElse(new Rectangle(0, 0, width, height))

      g.setRenderingHint(RenderingHints.KEY_TEXT_ANTIALIASING, RenderingHints.VALUE_TEXT_ANTIALIAS_ON)
      g.setColor(metrics.bgColor)
      g.fillRect(clip.x, clip.y, clip.width, clip.height)

      val firstVisibleLine = Math.max(0, (state.scroll.y + clip.y) / lineHeight)
      val lastVisibleLine = Math.min(
         pieceTable.lineCount, 
         (state.scroll.y + clip.y + clip.height) / lineHeight + 1,
      )
      val contentX = state.gutterWidth
      val contentWidth = Math.max(0, width - state.gutterWidth - EditorStyleMetrics.scrollbarWidth)

      val contentG = g.create(contentX, 0, contentWidth, height).asInstanceOf[Graphics2D]
      contentG.setRenderingHint(RenderingHints.KEY_TEXT_ANTIALIASING, RenderingHints.VALUE_TEXT_ANTIALIAS_ON)
      contentG.setFont(metrics.font)
      contentG.translate(0, -state.scroll.y)

      paintSelection(contentG, pieceTable, state, metrics, firstVisibleLine, lastVisibleLine, lineHeight)
      paintText(contentG, metrics, pieceTable, lineHeight, firstVisibleLine, lastVisibleLine, syntax)
      paintDiagnostics(contentG, metrics, pieceTable, lineHeight, firstVisibleLine, lastVisibleLine, diagnostics)
      link.foreach(paintLink(contentG, metrics, lineHeight, _))
      paintCaret(contentG, state, metrics)
      contentG.dispose()

      paintGutter(g, state, metrics, firstVisibleLine, lastVisibleLine, lineHeight)
      paintScrollbar(g, pieceTable, state, metrics, diagnostics, width, height, lineHeight)

   def paintText(
      contentG: Graphics2D, 
      metrics: EditorStyleMetrics,
      pieceTable: MutablePieceTable,
      lineHeight: Int,
      firstVisibleLine: Int, 
      lastVisibleLine: Int, 
      syntax: Option[SyntaxDocument],
   ): Unit =
      val lastLine = Math.min(lastVisibleLine, pieceTable.lineCount)
      val highlights = syntax.fold((_: Int) => Vector.empty[Highlight])(_.highlights(firstVisibleLine, lastLine))

      for lineIndex <- firstVisibleLine until lastLine do
         val baselineY = lineHeight * lineIndex + metrics.fontMetrics.getAscent()
         paintLine(contentG, metrics, pieceTable.lines(lineIndex), highlights(lineIndex), baselineY)

   def paintLine(
      g: Graphics2D,
      metrics: EditorStyleMetrics,
      text: String,
      highlights: Vector[Highlight],
      baselineY: Int,
   ): Unit =
      if highlights.isEmpty then
         g.setColor(metrics.fontColor)
         g.drawString(text, 0, baselineY)
      else
         val charWidth = metrics.fontMetrics.charWidth('W')

         def part(from: Int, until: Int, color: Color): Unit =
            val start = Math.min(from, text.length)
            val end = Math.min(until, text.length)

            if start < end then
               g.setColor(color)
               g.drawString(text.substring(start, end), start * charWidth, baselineY)

         val last = highlights.foldLeft(0): (col, highlight) =>
            part(col, highlight.from, metrics.fontColor)
            part(highlight.from, highlight.until, highlight.color)
            highlight.until

         part(last, text.length, metrics.fontColor)

   def paintDiagnostics(
      g: Graphics2D,
      metrics: EditorStyleMetrics,
      pieceTable: MutablePieceTable,
      lineHeight: Int,
      firstVisibleLine: Int,
      lastVisibleLine: Int,
      diagnostics: Iterable[Diagnostic],
   ): Unit =
      val charWidth = metrics.fontMetrics.charWidth('W')
      val lastLine = Math.min(lastVisibleLine, pieceTable.lineCount)

      for
         diagnostic <- diagnostics
         range = diagnostic.range
         line <- Math.max(range.start.line, firstVisibleLine) to Math.min(range.end.line, lastLine - 1)
      do
         val length = pieceTable.lines(line).length
         val from = if line == range.start.line then Math.min(range.start.column, length) else 0
         val until = if line == range.end.line then Math.min(range.end.column, length) else length
         val x = from * charWidth
         val width = Math.max(until - from, 0) * charWidth
         val y = lineHeight * line + metrics.fontMetrics.getAscent() + metrics.fontMetrics.getDescent() / 2 + 1

         g.setColor(severityColor(diagnostic.severity))
         paintWave(g, x, if width == 0 then charWidth else width, y)

   def paintLink(g: Graphics2D, metrics: EditorStyleMetrics, lineHeight: Int, range: TextRange): Unit =
      val charWidth = metrics.fontMetrics.charWidth('W')
      val y = lineHeight * range.start.line + metrics.fontMetrics.getAscent() + 2
      val until = if range.end.line == range.start.line then range.end.column else range.start.column + 1

      g.setColor(metrics.fontColor)
      g.fillRect(range.start.column * charWidth, y, (until - range.start.column) * charWidth, 1)

   def paintWave(g: Graphics2D, x: Int, width: Int, y: Int): Unit =
      val step = 3
      val count = width / step + 1
      val xs = Array.tabulate(count)(i => x + i * step)
      val ys = Array.tabulate(count)(i => if i % 2 == 0 then y + 2 else y)

      g.drawPolyline(xs, ys, count)

   def severityColor(severity: Severity): Color = severity match
      case Severity.Error   => Color(0xf14c4c)
      case Severity.Warning => Color(0xcca700)
      case Severity.Info    => Color(0x3794ff)

   def paintSelection(
      g: Graphics2D,
      pieceTable: MutablePieceTable,
      state: EditorState,
      metrics: EditorStyleMetrics,
      firstVisibleLine: Int,
      lastVisibleLine: Int,
      lineHeight: Int,
   ): Unit =
      if state.selection.isEmpty then 
         return

      val start = state.selection.start
      val end = state.selection.end

      g.setColor(new Color(80, 140, 255, 70))
      val from = Math.max(start.line, firstVisibleLine)
      val to = Math.min(end.line, lastVisibleLine - 1)
      val charWidth = metrics.fontMetrics.charWidth('W')

      for line <- from to to do
         val text = if line < pieceTable.lineCount then pieceTable.lines(line) else ""
         val colStart = if line == start.line then start.col else 0
         val colEnd = if line == end.line then end.col else text.length()

         val x1 = Math.min(colStart, text.length()) * charWidth
         val x2 = Math.min(colEnd, text.length()) * charWidth
         val width = Math.max(x2 - x1, if colEnd > colStart then 0 else 6)

         g.fillRect(x1, lineHeight * line, Math.max(width, 6), lineHeight)

   def paintCaret(g: Graphics2D, state: EditorState, metrics: EditorStyleMetrics): Unit =
      if !state.caretVisible then
         return

      val deltaX = metrics.fontMetrics.charWidth('W')
      val deltaY = metrics.fontMetrics.getHeight()
      val caretHeight = metrics.fontMetrics.getHeight()
      val position = state.caret.position

      g.setColor(metrics.fontColor)
      g.fillRect(position.col * deltaX, position.line * deltaY, EditorStyleMetrics.caretWidth, caretHeight)

   def paintGutter(
      g: Graphics2D,
      state: EditorState,
      metrics: EditorStyleMetrics,
      firstVisibleLine: Int,
      lastVisibleLine: Int,
      lineHeight: Int,
   ): Unit =
      val base = metrics.bgColor
      val lineNumberColor = new Color(metrics.fontColor.getRed(), metrics.fontColor.getGreen(), metrics.fontColor.getBlue(), 140)
      val height = metrics.size.height

      g.setColor(base)
      g.fillRect(0, 0, state.gutterWidth, height)
      g.setFont(metrics.font)
      g.setColor(lineNumberColor)

      for lineIndex <- firstVisibleLine until lastVisibleLine do
         val label = String.valueOf(lineIndex + 1)
         val textWidth = metrics.fontMetrics.stringWidth(label)
         val y = lineHeight * lineIndex - state.scroll.y + metrics.fontMetrics.getAscent()
         g.drawString(label, state.gutterWidth - textWidth - EditorStyleMetrics.gutterRightMargin, y)

      g.setColor(metrics.xideStyle.shiftAccent(0.15f))
      g.drawLine(state.gutterWidth - 1, 0, state.gutterWidth - 1, height)

   def paintScrollbar(
      g: Graphics2D,
      pieceTable: MutablePieceTable,
      state: EditorState,
      metrics: EditorStyleMetrics,
      diagnostics: Iterable[Diagnostic],
      width: Int,
      height: Int,
      lineHeight: Int,
   ): Unit =
      val trackX = width - EditorStyleMetrics.scrollbarWidth
      val contentHeight = Math.max(1, pieceTable.lineCount * lineHeight)

      paintMarkers(g, diagnostics, trackX, height, lineHeight, contentHeight)

      if contentHeight > height then
         val (thumbY, thumbHeight) = EditorStyleMetrics.thumbSpan(height, contentHeight, state.scroll.y)
         g.setColor(thumbColor(state, metrics.xideStyle.isDarkTheme))
         g.fillRect(trackX, thumbY, EditorStyleMetrics.scrollbarWidth, thumbHeight)

   private def paintMarkers(
      g: Graphics2D,
      diagnostics: Iterable[Diagnostic],
      trackX: Int,
      height: Int,
      lineHeight: Int,
      contentHeight: Int,
   ): Unit =
      val scale = height.toDouble / Math.max(contentHeight, height)
      val markerHeight = Math.max(3, (lineHeight * scale).round.toInt)
      val markerWidth = EditorStyleMetrics.scrollbarWidth / 2
      val worst = diagnostics
         .filter(diagnostic => diagnostic.severity == Severity.Error || diagnostic.severity == Severity.Warning)
         .groupMapReduce(_.range.start.line)(_.severity)((a, b) => if a.ordinal <= b.ordinal then a else b)

      for (line, severity) <- worst.toList.sortBy(_._2.ordinal).reverse do
         val y = Math.min(height - markerHeight, (line * lineHeight * scale).toInt)
         g.setColor(severityColor(severity))
         g.fillRect(trackX + EditorStyleMetrics.scrollbarWidth - markerWidth, y, markerWidth, markerHeight)

   private def thumbColor(state: EditorState, dark: Boolean): Color =
      (state.draggingScrollbar, state.hoveringThumb, dark) match
         case (true, _, true)      => Color(191, 191, 191, 102)
         case (true, _, false)     => Color(0, 0, 0, 153)
         case (false, true, _)     => Color(100, 100, 100, 179)
         case (false, false, true) => Color(121, 121, 121, 102)
         case _                    => Color(100, 100, 100, 102)