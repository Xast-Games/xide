package org.xast.xide.search_plugin

import java.awt.{Color, Dimension, FontMetrics, Graphics2D, Rectangle, RenderingHints}
import java.nio.file.Path
import javax.swing.{JComponent, Scrollable, SwingConstants, UIManager}

import scala.collection.mutable
import scala.swing.Component
import scala.swing.event.{Key, KeyPressed, MouseExited, MouseMoved, MousePressed}

import org.xast.xide.core.utils.{LucideIcon, discard}
import org.xast.xide.ui.utils.{FileIconProvider, XideStyle}

final class ResultsView(workspace: () => Option[Path], open: (Path, LineMatch) => Unit) extends Component:

   private val style = XideStyle.getCurrent()
   private val fileFont = style.uiFont.deriveFont(15f)
   private val lineFont = style.uiFont.deriveFont(14f)
   private val folderFont = style.uiFont.deriveFont(13f)
   private val text = Option(UIManager.getColor("Tree.textForeground")).getOrElse(Color.LIGHT_GRAY)
   private val dim = ResultsView.mix(text, style.backgroundColor, 0.45f)
   private val highlight = ResultsView.withAlpha(Option(UIManager.getColor("Component.accentColor")).getOrElse(Color.ORANGE), 90)
   private val iconColor = Color(200, 200, 200)
   private val chevronRight = LucideIcon.ChevronRight.icon(14, dim)
   private val chevronDown = LucideIcon.ChevronDown.icon(14, dim)

   private val files = mutable.ArrayBuffer.empty[FileMatches]
   private val collapsed = mutable.Set.empty[Path]
   private val rows = mutable.ArrayBuffer.empty[ResultsView.Row]
   private var hovered: Option[Int] = None
   private var selected: Option[Int] = None

   override lazy val peer: JComponent = new JComponent with SuperMixin with Scrollable:
      override def getPreferredScrollableViewportSize: Dimension = getPreferredSize
      override def getScrollableUnitIncrement(visible: Rectangle, orientation: Int, direction: Int): Int = ResultsView.rowHeight
      override def getScrollableBlockIncrement(visible: Rectangle, orientation: Int, direction: Int): Int =
         if orientation == SwingConstants.VERTICAL then visible.height - ResultsView.rowHeight else visible.width
      override def getScrollableTracksViewportWidth: Boolean = true
      override def getScrollableTracksViewportHeight: Boolean = false

   opaque    = false
   focusable = true
   resize()

   listenTo(mouse.clicks, mouse.moves, keys)

   reactions += {
      case e: MouseMoved =>
         hover(rowAt(e.point.y))

      case _: MouseExited =>
         hover(None)

      case e: MousePressed =>
         discard(peer.requestFocusInWindow())
         rowAt(e.point.y).foreach(activate)

      case e: KeyPressed =>
         e.key match
            case Key.Down  => move(1)
            case Key.Up    => move(-1)
            case Key.Enter => selected.foreach(activate)
            case Key.Left  => selected.foreach(index => fold(index, collapse = true))
            case Key.Right => selected.foreach(index => fold(index, collapse = false))
            case _         => ()
   }

   def clear(): Unit =
      files.clear()
      collapsed.clear()
      rows.clear()
      hovered = None
      selected = None
      resize()
      repaint()

   def add(found: Seq[FileMatches]): Unit =
      if found.nonEmpty then
         files ++= found
         found.foreach(appendRows)
         resize()
         repaint()

   override protected def paintComponent(g: Graphics2D): Unit =
      g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)
      g.setRenderingHint(RenderingHints.KEY_TEXT_ANTIALIASING, RenderingHints.VALUE_TEXT_ANTIALIAS_ON)

      val clip = Option(g.getClipBounds).getOrElse(Rectangle(0, 0, size.width, size.height))
      val first = (clip.y / ResultsView.rowHeight).max(0)
      val last = ((clip.y + clip.height) / ResultsView.rowHeight).min(rows.size - 1)

      (first to last).foreach(index => paintRow(g, index, index * ResultsView.rowHeight))

   private def paintRow(g: Graphics2D, index: Int, y: Int): Unit =
      val width = size.width
      val fill =
         if selected.contains(index) then Some(style.shiftAccent(-0.4f))
         else if hovered.contains(index) then Some(style.shiftAccent(-0.2f))
         else None

      fill.foreach: color =>
         g.setColor(color)
         g.fillRoundRect(0, y, width, ResultsView.rowHeight, 12, 12)

      rows(index) match
         case ResultsView.Row.File(found) =>
            val chevron = if collapsed.contains(found.file) then chevronRight else chevronDown
            chevron.paintIcon(peer, g, 4, y + (ResultsView.rowHeight - 14) / 2)
            FileIconProvider.getIconForFile(found.file.toFile).icon(16, iconColor).paintIcon(peer, g, 22, y + (ResultsView.rowHeight - 16) / 2)

            val count = found.matches.size.toString
            g.setFont(folderFont)
            val countMetrics = g.getFontMetrics
            val badgeWidth = countMetrics.stringWidth(count) + 12
            val badgeX = width - badgeWidth - 6
            g.setColor(style.shiftAccent(-0.3f))
            g.fillRoundRect(badgeX, y + 5, badgeWidth, ResultsView.rowHeight - 10, ResultsView.rowHeight - 10, ResultsView.rowHeight - 10)
            g.setColor(text)
            g.drawString(count, badgeX + 6, baseline(countMetrics, y))

            val textClip = g.getClip
            g.clipRect(0, y, badgeX - 6, ResultsView.rowHeight)

            g.setFont(fileFont)
            val nameMetrics = g.getFontMetrics
            val name = found.file.getFileName.toString
            g.setColor(text)
            g.drawString(name, 44, baseline(nameMetrics, y))

            g.setFont(folderFont)
            g.setColor(dim)
            g.drawString(folder(found.file), 44 + nameMetrics.stringWidth(name) + 8, baseline(g.getFontMetrics, y))
            g.setClip(textClip)

         case ResultsView.Row.Match(_, line) =>
            val textClip = g.getClip
            g.clipRect(0, y, width - 6, ResultsView.rowHeight)
            g.setFont(lineFont)

            val metrics = g.getFontMetrics
            val x = 40
            val room = width - 6 - x
            val found = line.preview.substring(line.from, line.until)
            val after = line.preview.substring(line.until)
            val foundWidth = metrics.stringWidth(found)
            val before = fitted(line.preview.substring(0, line.from), metrics, room - foundWidth)
            val foundX = x + metrics.stringWidth(before)

            g.setColor(highlight)
            g.fillRoundRect(foundX - 1, y + 5, foundWidth + 2, ResultsView.rowHeight - 10, 6, 6)

            g.setColor(text)
            g.drawString(before, x, baseline(metrics, y))
            g.drawString(found, foundX, baseline(metrics, y))
            g.drawString(after, foundX + foundWidth, baseline(metrics, y))
            g.setClip(textClip)

   private def fitted(before: String, metrics: FontMetrics, room: Int): String =
      if metrics.stringWidth(before) <= room then before
      else
         val target = (room / 3).max(0)
         val widths = before.reverseIterator.map(metrics.charWidth).scanLeft(0)(_ + _)
         val start = before.length - widths.takeWhile(_ <= target).size + 1
         val word = before.indexWhere(char => !char.isLetterOrDigit && char != '_', start) match
            case -1    => start
            case index => index + 1
         "…" + before.substring(word.min(before.length)).stripLeading()

   private def baseline(metrics: FontMetrics, y: Int): Int =
      y + (ResultsView.rowHeight - metrics.getHeight) / 2 + metrics.getAscent

   private def appendRows(found: FileMatches): Unit =
      rows += ResultsView.Row.File(found)
      if !collapsed.contains(found.file) then found.matches.foreach(line => rows += ResultsView.Row.Match(found, line))

   private def rebuild(): Unit =
      rows.clear()
      files.foreach(appendRows)
      resize()
      repaint()

   private def resize(): Unit =
      preferredSize = Dimension(0, rows.size * ResultsView.rowHeight)
      revalidate()

   private def rowAt(y: Int): Option[Int] =
      Some(y / ResultsView.rowHeight).filter(index => y >= 0 && index < rows.size)

   private def hover(row: Option[Int]): Unit =
      if row != hovered then
         hovered = row
         repaint()

   private def activate(index: Int): Unit =
      select(index)
      rows(index) match
         case ResultsView.Row.File(found)       => toggle(found.file, !collapsed.contains(found.file))
         case ResultsView.Row.Match(found, line) => open(found.file, line)

   private def fold(index: Int, collapse: Boolean): Unit =
      rows(index) match
         case ResultsView.Row.File(found) => toggle(found.file, collapse)
         case ResultsView.Row.Match(found, _) if collapse =>
            toggle(found.file, collapse = true)
         case _ => ()

   private def toggle(file: Path, collapse: Boolean): Unit =
      if collapse then collapsed += file else collapsed -= file
      rebuild()
      val index = rows.indexWhere:
         case ResultsView.Row.File(found) => found.file == file
         case _                           => false
      if index >= 0 then select(index)

   private def move(step: Int): Unit =
      if rows.nonEmpty then
         select(selected.fold(if step > 0 then 0 else rows.size - 1)(index => (index + step).max(0).min(rows.size - 1)))

   private def select(index: Int): Unit =
      selected = Some(index)
      peer.scrollRectToVisible(Rectangle(0, index * ResultsView.rowHeight, 1, ResultsView.rowHeight))
      repaint()

   private def folder(file: Path): String =
      Option(file.getParent).fold(""): dir =>
         workspace().filter(dir.startsWith).fold(dir.toString)(root => root.relativize(dir).toString)

object ResultsView:

   private val rowHeight = 28

   private enum Row:
      case File(found: FileMatches)
      case Match(found: FileMatches, line: LineMatch)

   private def mix(a: Color, b: Color, fraction: Float): Color =
      def channel(x: Int, y: Int) = (x + (y - x) * fraction).round
      Color(channel(a.getRed, b.getRed), channel(a.getGreen, b.getGreen), channel(a.getBlue, b.getBlue))

   private def withAlpha(color: Color, alpha: Int): Color =
      Color(color.getRed, color.getGreen, color.getBlue, alpha)
