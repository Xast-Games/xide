package org.xast.xide.ui.editor

import java.awt.RenderingHints
import scala.swing.Graphics2D
import java.awt.Color
import java.awt.Rectangle

import org.xast.xide.ui.syntax.{Highlight, SyntaxHighlighter}

object EditorRenderer:

   def paint(
      g: Graphics2D,
      pieceTable: MutablePieceTable,
      state: EditorState,
      metrics: EditorStyleMetrics,
      highlighter: Option[SyntaxHighlighter],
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
      paintText(contentG, metrics, pieceTable, lineHeight, firstVisibleLine, lastVisibleLine, highlighter)
      paintCaret(contentG, state, metrics)
      contentG.dispose()

      paintGutter(g, state, metrics, firstVisibleLine, lastVisibleLine, lineHeight)
      paintScrollbar(g, pieceTable, state, metrics, width, height, lineHeight)

   def paintText(
      contentG: Graphics2D, 
      metrics: EditorStyleMetrics,
      pieceTable: MutablePieceTable,
      lineHeight: Int,
      firstVisibleLine: Int, 
      lastVisibleLine: Int, 
      highlighter: Option[SyntaxHighlighter],
   ): Unit =
      val lastLine = Math.min(lastVisibleLine, pieceTable.lineCount)
      val highlights = highlighter.fold((_: Int) => Vector.empty[Highlight])(_.highlights(firstVisibleLine, lastLine))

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
      width: Int,
      height: Int,
      lineHeight: Int,
   ): Unit =
      val contentHeight = Math.max(1, pieceTable.lineCount * lineHeight)
      if contentHeight <= height then
         return

      val trackX = width - EditorStyleMetrics.scrollbarWidth
      g.setColor(
         if metrics.xideStyle.isDarkTheme then 
            new Color(255, 255, 255, 30) 
         else 
            new Color(0, 0, 0, 40)
      )
      g.fillRect(trackX, 0, EditorStyleMetrics.scrollbarWidth, height)

      val thumbHeight = EditorStyleMetrics.computeThumbHeight(height, contentHeight)
      val maxScrollY = contentHeight - height
      val maxThumbY = height - thumbHeight
      val thumbY = 
         if maxScrollY <= 0 then 
            0 
         else 
            (state.scroll.y.toLong * maxThumbY / maxScrollY).toInt

      g.setColor(
         if state.hoveringScrollbar || state.draggingScrollbar then
            metrics.xideStyle.shiftAccent(0.5f)
         else
            metrics.xideStyle.shiftAccent(0.35f)
      )
      g.fillRect(trackX + 2, thumbY, EditorStyleMetrics.scrollbarWidth - 4, thumbHeight)