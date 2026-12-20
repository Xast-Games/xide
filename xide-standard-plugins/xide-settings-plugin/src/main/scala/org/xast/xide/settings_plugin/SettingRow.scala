package org.xast.xide.settings_plugin

import java.awt.{Dimension, Graphics2D, Insets, RenderingHints}
import java.awt.image.BufferedImage
import javax.swing.ImageIcon
import javax.swing.text.DefaultCaret

import scala.swing.{Alignment, BorderPanel, CheckBox, ComboBox, Component, GridBagPanel, Label, Swing, TextArea, TextField}
import scala.swing.event.{ButtonClicked, FocusLost, Key, KeyPressed, SelectionChanged}

import org.xast.xide.core.config.{Setting, SettingKind, XideConfig}
import org.xast.xide.core.utils.LucideIcon
import org.xast.xide.plugin.XideHost
import org.xast.xide.ui.components.PanelStyle
import org.xast.xide.ui.utils.XideStyle

final class SettingRow[A](val group: String, val setting: Setting[A], host: XideHost) extends GridBagPanel:

   private val editor: ValueEditor[A] = ValueEditor.of(setting, value => host.change(setting, Some(value)))
   private val reset = PanelStyle.button(LucideIcon.RotateCcw, "Reset to default")
   private val details = SettingRow.details(setting)

   private val caption = new Label(setting.title):
      font                = PanelStyle.uiFont(15f)
      horizontalAlignment = Alignment.Left
      preferredSize       = Dimension(SettingRow.labelWidth, 32)
      tooltip             = details

   opaque           = false
   xLayoutAlignment = 0.0
   border           = Swing.EmptyBorder(3, 4, 3, 0)
   reset.peer.setDisabledIcon(ImageIcon(BufferedImage(16, 16, BufferedImage.TYPE_INT_ARGB)))
   editor.component.tooltip = details

   add(caption, cell(0, 0.0, GridBagPanel.Anchor.NorthWest))
   add(editor.component, cell(1, 1.0, GridBagPanel.Anchor.West))
   add(reset, cell(2, 0.0, GridBagPanel.Anchor.North))

   listenTo(reset)
   reactions += { case ButtonClicked(`reset`) => host.change(setting, None) }

   show(host.config)

   def show(config: XideConfig): Unit =
      editor.show(setting.read(config))
      reset.enabled = setting.stored(config).isDefined

   def matches(words: List[String]): Boolean =
      val text = s"$group ${setting.title} ${setting.description} ${setting.section}.${setting.key}".toLowerCase
      words.forall(text.contains)

   private def cell(column: Int, weight: Double, anchor: GridBagPanel.Anchor.Value): Constraints =
      val constraints = Constraints()
      constraints.gridx   = column
      constraints.weightx = weight
      constraints.anchor  = anchor
      constraints.fill    = if column == 1 then GridBagPanel.Fill.Horizontal else GridBagPanel.Fill.None
      constraints.insets  = Insets(0, if column == 2 then 6 else 0, 0, 0)
      constraints

object SettingRow:

   val labelWidth: Int = 260

   private def details(setting: Setting[?]): String =
      val restart = if setting.restart then "<br><i>Applies after restart</i>" else ""
      val description = setting.description.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")
      s"<html>$description<br><code>${setting.section}.${setting.key}</code>$restart</html>"

trait ValueEditor[A]:
   def component: Component
   def show(value: A): Unit

object ValueEditor:

   def of[A](setting: Setting[A], commit: A => Unit): ValueEditor[A] = setting.kind match
      case SettingKind.Flag            => flag(commit)
      case SettingKind.Text            => plain(commit)
      case SettingKind.Choice(options) => choice(options, commit)
      case SettingKind.Number(min, max) => number(min, max, commit)
      case SettingKind.Texts           => lines(commit)

   private def flag(commit: Boolean => Unit): ValueEditor[Boolean] =
      new ValueEditor[Boolean]:
         private var shown = false

         val component: CheckBox = new CheckBox:
            opaque = false
            font   = PanelStyle.uiFont(14f)

         component.reactions += { case ButtonClicked(_) => if component.selected != shown then commit(component.selected) }

         def show(value: Boolean): Unit =
            shown = value
            component.selected = value

   private def plain(commit: String => Unit): ValueEditor[String] =
      field[String](Some(_), identity, commit)

   private def number(min: Long, max: Long, commit: Long => Unit): ValueEditor[Long] =
      field[Long](_.trim.toLongOption.filter(number => number >= min && number <= max), _.toString, commit, s"A whole number from $min to $max")

   private def field[A](parse: String => Option[A], format: A => String, commit: A => Unit, hint: String = ""): ValueEditor[A] =
      new ValueEditor[A]:
         private var shown = ""

         private val input = new TextField:
            font = PanelStyle.uiFont(14f)
            peer.setMargin(Insets(5, 8, 5, 4))
            peer.putClientProperty("FlatLaf.style", PanelStyle.fieldStyle(10))
            if hint.nonEmpty then tooltip = hint
            listenTo(this, keys)
            reactions += {
               case KeyPressed(_, Key.Enter, _, _)  => apply()
               case KeyPressed(_, Key.Escape, _, _) => text = shown
               case FocusLost(_, _, _)              => apply()
            }

            def apply(): Unit =
               parse(text) match
                  case Some(value) =>
                     peer.putClientProperty("JComponent.outline", null)
                     if text != shown then commit(value)

                  case None =>
                     peer.putClientProperty("JComponent.outline", "error")

         val component: Component = input

         def show(value: A): Unit =
            shown = format(value)
            if !input.hasFocus then
               input.text = shown
               input.peer.putClientProperty("JComponent.outline", null)

   private def choice(options: List[String], commit: String => Unit): ValueEditor[String] =
      new ValueEditor[String]:
         private var shown = ""
         private val combo = new ComboBox(options):
            font = PanelStyle.uiFont(14f)
            peer.putClientProperty("FlatLaf.style", s"${PanelStyle.fieldStyle(10)}; buttonBackground: ${PanelStyle.hex(PanelStyle.fill)}; buttonSeparatorWidth: 0")

         val component: Component = combo

         combo.listenTo(combo.selection)
         combo.reactions += { case SelectionChanged(_) => if combo.selection.item != shown then commit(combo.selection.item) }

         def show(value: String): Unit =
            shown = value
            combo.selection.item = value

   private def lines(commit: List[String] => Unit): ValueEditor[List[String]] =
      new ValueEditor[List[String]]:
         private var shown = List.empty[String]

         private val area = new TextArea:
            font    = XideStyle.getCurrent().codeFont.deriveFont(15f)
            opaque  = false
            border  = Swing.EmptyBorder(6, 10, 6, 10)
            listenTo(this)
            reactions += { case FocusLost(_, _, _) => apply() }

            def apply(): Unit =
               val values = text.linesIterator.map(_.trim).filter(_.nonEmpty).toList
               if values != shown then commit(values)

         val component: Component = Rounded(area)

         def show(value: List[String]): Unit =
            shown = value
            if !area.hasFocus then
               val caret = area.peer.getCaret.asInstanceOf[DefaultCaret]
               caret.setUpdatePolicy(DefaultCaret.NEVER_UPDATE)
               area.text = value.mkString("\n")
               area.rows = value.size.max(1)
               caret.setUpdatePolicy(DefaultCaret.UPDATE_WHEN_ON_EDT)

private final class Rounded(inner: Component) extends BorderPanel:

   opaque = false
   layout(inner) = BorderPanel.Position.Center

   override def paintComponent(g: Graphics2D): Unit =
      g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)
      g.setColor(PanelStyle.fill)
      g.fillRoundRect(0, 0, size.width, size.height, 20, 20)
      super.paintComponent(g)
