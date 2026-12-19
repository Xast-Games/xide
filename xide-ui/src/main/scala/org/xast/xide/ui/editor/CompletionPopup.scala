package org.xast.xide.ui.editor

import java.awt.{Color, Component as AwtComponent, Dimension, Font, Graphics, Graphics2D, Point, Rectangle, RenderingHints, Toolkit}
import java.awt.event.{MouseAdapter, MouseEvent}
import javax.swing.{BorderFactory, DefaultListModel, JComponent, JList, JScrollPane, ListCellRenderer, ListSelectionModel, Popup, PopupFactory, ScrollPaneConstants, SwingUtilities, UIManager}

import org.xast.xide.ui.navigation.Completion
import org.xast.xide.ui.utils.XideStyle

final class CompletionPopup(owner: JComponent, accept: Completion => Unit):

   private val model = DefaultListModel[Completion]()
   private val list = JList[Completion](model)
   private val row = CompletionRow()
   private val scroll = JScrollPane(list, ScrollPaneConstants.VERTICAL_SCROLLBAR_AS_NEEDED, ScrollPaneConstants.HORIZONTAL_SCROLLBAR_NEVER)
   private var popup: Option[(Popup, Rectangle)] = None

   list.setFocusable(false)
   list.setSelectionMode(ListSelectionModel.SINGLE_SELECTION)
   list.setCellRenderer(row)
   scroll.setFocusable(false)
   scroll.setBorder(BorderFactory.createLineBorder(CompletionPopup.border))

   list.addMouseListener(new MouseAdapter:
      override def mousePressed(event: MouseEvent): Unit =
         val index = list.locationToIndex(event.getPoint)
         if index >= 0 then accept(model.get(index))
   )

   def visible: Boolean =
      popup.isDefined

   def selected: Option[Completion] =
      Option(list.getSelectedValue)

   def show(items: Vector[Completion], prefix: String, font: Font, background: Color, anchor: Rectangle): Unit =
      if items.isEmpty then hide()
      else
         row.style(prefix, font, background)
         list.setBackground(background)
         list.setFixedCellHeight(row.rowHeight)

         val kept = selected.map(_.name)
         model.clear()
         items.foreach(model.addElement)
         list.setSelectedIndex(Math.max(0, kept.fold(0)(name => items.indexWhere(_.name == name))))
         list.ensureIndexIsVisible(list.getSelectedIndex)

         val width = Math.min(CompletionPopup.widest, Math.max(CompletionPopup.narrowest, items.take(CompletionPopup.measured).map(row.widthOf).max))
         val height = Math.min(items.size, CompletionPopup.rows) * row.rowHeight + 2
         val bounds = place(anchor, Dimension(width + scrollbar(items.size), height))

         if !popup.exists(_._2 == bounds) then
            hide()
            scroll.setPreferredSize(bounds.getSize)
            val shown = PopupFactory.getSharedInstance.getPopup(owner, scroll, bounds.x, bounds.y)
            shown.show()
            popup = Some(shown -> bounds)
         else
            list.repaint()

   def hide(): Unit =
      popup.foreach(_._1.hide())
      popup = None

   def move(delta: Int): Unit =
      if !model.isEmpty then
         val size = model.getSize
         val current = list.getSelectedIndex
         val next =
            if Math.abs(delta) == 1 then Math.floorMod(current + delta, size)
            else Math.max(0, Math.min(size - 1, current + delta))

         list.setSelectedIndex(next)
         list.ensureIndexIsVisible(next)

   def page: Int =
      CompletionPopup.rows - 1

   private def scrollbar(count: Int): Int =
      if count > CompletionPopup.rows then UIManager.getInt("ScrollBar.width").max(10) else 0

   private def place(anchor: Rectangle, size: Dimension): Rectangle =
      val below = Point(anchor.x, anchor.y + anchor.height)
      val above = Point(anchor.x, anchor.y)
      SwingUtilities.convertPointToScreen(below, owner)
      SwingUtilities.convertPointToScreen(above, owner)

      val configuration = owner.getGraphicsConfiguration
      val screen = Option(configuration).fold(Rectangle(Toolkit.getDefaultToolkit.getScreenSize)): configuration =>
         val insets = Toolkit.getDefaultToolkit.getScreenInsets(configuration)
         val bounds = configuration.getBounds
         Rectangle(bounds.x + insets.left, bounds.y + insets.top, bounds.width - insets.left - insets.right, bounds.height - insets.top - insets.bottom)

      val x = Math.max(screen.x, Math.min(below.x, screen.x + screen.width - size.width))
      val y = if below.y + size.height <= screen.y + screen.height then below.y else Math.max(screen.y, above.y - size.height)
      Rectangle(x, y, size.width, size.height)

object CompletionPopup:

   private val rows = 10
   private val narrowest = 320
   private val widest = 760
   private val measured = 40

   private def border: Color =
      Option(UIManager.getColor("Component.borderColor")).getOrElse(Color(0x3c3f45))

private final class CompletionRow extends JComponent with ListCellRenderer[Completion]:

   private var completion = Completion("", "", "")
   private var chosen = false
   private var prefix = ""
   private var fill = Color.BLACK
   private var rowFont = Font(Font.MONOSPACED, Font.PLAIN, 14)
   private val gap = 8

   def rowHeight: Int =
      getFontMetrics(rowFont).getHeight + 6

   def style(prefix: String, rowFont: Font, fill: Color): Unit =
      this.prefix = prefix
      this.rowFont = rowFont
      this.fill = fill

   def widthOf(item: Completion): Int =
      val metrics = getFontMetrics(rowFont)
      val detail = if item.detail.isEmpty then 0 else gap * 3 + getFontMetrics(detailFont).stringWidth(item.detail)
      glyphWidth + gap + metrics.stringWidth(item.name) + detail + gap

   override def getListCellRendererComponent(list: JList[? <: Completion], value: Completion, index: Int, selected: Boolean, focused: Boolean): AwtComponent =
      completion = value
      chosen = selected
      this

   override def paintComponent(graphics: Graphics): Unit =
      val g = graphics.asInstanceOf[Graphics2D]
      g.setRenderingHint(RenderingHints.KEY_TEXT_ANTIALIASING, RenderingHints.VALUE_TEXT_ANTIALIAS_ON)
      g.setColor(if chosen then selection else fill)
      g.fillRect(0, 0, getWidth, getHeight)

      val metrics = getFontMetrics(rowFont)
      val baseline = (getHeight - metrics.getHeight) / 2 + metrics.getAscent
      val (letter, color) = glyph(completion.kind)

      g.setFont(rowFont.deriveFont(Font.BOLD))
      g.setColor(color)
      g.drawString(letter, gap + (glyphWidth - g.getFontMetrics.stringWidth(letter)) / 2, baseline)

      var x = gap + glyphWidth + gap
      g.setFont(rowFont)
      val matched = matches

      completion.name.indices.foreach: i =>
         val char = completion.name.substring(i, i + 1)
         g.setColor(if matched(i) then accent else text)
         g.drawString(char, x, baseline)
         x += metrics.stringWidth(char)

      if completion.detail.nonEmpty then
         g.setFont(detailFont)
         val detailMetrics = g.getFontMetrics
         val room = getWidth - x - gap * 4
         val shown = fit(completion.detail, room, detailMetrics.stringWidth)

         if shown.nonEmpty then
            g.setColor(muted)
            g.drawString(shown, getWidth - gap - detailMetrics.stringWidth(shown), baseline)

   private def matches: Set[Int] =
      if prefix.isEmpty then Set.empty
      else if completion.name.regionMatches(true, 0, prefix, 0, prefix.length) then prefix.indices.toSet
      else
         val name = completion.name.toLowerCase
         var at = 0
         prefix.toLowerCase.flatMap: char =>
            val found = name.indexOf(char, at)
            at = found + 1
            Option.when(found >= 0)(found)
         .toSet

   private def fit(text: String, room: Int, width: String => Int): String =
      if width(text) <= room then text
      else
         val cut = Iterator.from(text.length - 1, -1).takeWhile(_ > 0).find(end => width(text.take(end) + "…") <= room)
         cut.fold("")(end => text.take(end) + "…")

   private def glyph(kind: String): (String, Color) =
      val syntax = XideStyle.getCurrent().theme.syntax

      def colored(capture: String): Color =
         syntax.color(capture).getOrElse(text)

      kind match
         case "function" | "method" => "ƒ" -> colored("function")
         case "macro"               => "!" -> colored("function.macro")
         case "field"               => "◆" -> colored("property")
         case "constant"            => "π" -> colored("constant")
         case "variant"             => "∷" -> colored("constant")
         case "class" | "type"      => "T" -> colored("type")
         case "interface"           => "I" -> colored("type")
         case "module"              => "{}" -> colored("keyword")
         case "keyword"             => "k" -> colored("keyword")
         case _                     => "x" -> colored("variable.parameter")

   private def glyphWidth: Int =
      getFontMetrics(rowFont).stringWidth("{}")

   private def detailFont: Font =
      rowFont.deriveFont(rowFont.getSize2D * 0.85f)

   private def text: Color =
      XideStyle.getCurrent().theme.editorForeground

   private def muted: Color =
      Color(text.getRed, text.getGreen, text.getBlue, 140)

   private def accent: Color =
      Option(UIManager.getColor("Component.accentColor")).getOrElse(Color(0x78a4f1))

   private def selection: Color =
      Option(UIManager.getColor("List.selectionBackground")).getOrElse(Color(0x2f4f7f))
