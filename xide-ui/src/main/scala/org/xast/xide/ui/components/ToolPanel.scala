package org.xast.xide.ui.components

import java.awt.{Color, Container, Dimension, Font, Insets}
import java.awt.event.{ContainerAdapter, ContainerEvent}
import javax.swing.{JButton, JComboBox, JSpinner, JTextField, SwingUtilities, UIManager}

import scala.swing.{AbstractButton, Alignment, BorderPanel, Button, Component, FlowPanel, Label, ScrollPane, Swing, TextField, ToggleButton}

import org.xast.xide.core.utils.LucideIcon
import org.xast.xide.ui.utils.XideStyle

class ToolPanel(title: String) extends BorderPanel:

   private val note = new Label:
      foreground          = PanelStyle.dim
      font                = PanelStyle.uiFont(13f)
      horizontalAlignment = Alignment.Left
      border              = Swing.EmptyBorder(0, 8, 0, 0)

   private val bar = new BorderPanel:
      opaque        = false
      preferredSize = Dimension(0, 28)
      layout(new Label(title.toUpperCase):
         font   = XideStyle.getCurrent().uiFont.deriveFont(Font.BOLD)
         border = Swing.EmptyBorder(0, 8, 0, 0)
      ) = BorderPanel.Position.West
      layout(note) = BorderPanel.Position.Center

   opaque      = false
   border      = Swing.EmptyBorder(16, 12, 8, 8)
   minimumSize = Dimension(240, 0)
   layout(bar) = BorderPanel.Position.North

   def actions(buttons: AbstractButton*): Unit =
      bar.layout(PanelStyle.buttons(buttons*)) = BorderPanel.Position.East
      bar.revalidate()

   def subtitle: String = note.text

   def subtitle_=(text: String): Unit =
      note.text = text

   def content: Option[Component] = layout.collectFirst { case (component, BorderPanel.Position.Center) => component }

   def content_=(component: Component): Unit =
      layout(component) = BorderPanel.Position.Center
      revalidate()
      repaint()

object PanelStyle:

   private def style = XideStyle.getCurrent()

   def tint: Color = if style.isDarkTheme then Color(0xc5c8ce) else Color(0x3b3f45)

   def dim: Color = if style.isDarkTheme then Color(0x8a8f98) else Color(0x6a6f78)

   def accent: Color = Option(UIManager.getColor("Component.accentColor")).getOrElse(tint)

   def fill: Color = style.shiftAccent(-0.3f)

   def uiFont(size: Float): Font = style.uiFont.deriveFont(size)

   def fieldStyle(arc: Int): String =
      s"arc: $arc; borderWidth: 1; focusWidth: 0; innerFocusWidth: 0; borderColor: ${hex(fill)}; " +
      s"focusedBorderColor: ${hex(accent)}; background: ${hex(fill)}"

   def adopt(root: java.awt.Component): Unit =
      root match
         case spinner: JSpinner =>
            spinner.putClientProperty("FlatLaf.style", s"${fieldStyle(8)}; buttonBackground: ${hex(fill)}; buttonSeparatorWidth: 0")

         case combo: JComboBox[?] =>
            combo.putClientProperty("FlatLaf.style", s"${fieldStyle(8)}; buttonBackground: ${hex(fill)}; buttonSeparatorWidth: 0")

         case field: JTextField if SwingUtilities.getAncestorOfClass(classOf[JSpinner], field) == null =>
            field.putClientProperty("FlatLaf.style", fieldStyle(8))
            field.setMargin(Insets(3, 6, 3, 4))

         case button: JButton if button.getClientProperty("JButton.buttonType") == null =>
            button.putClientProperty("FlatLaf.style", s"arc: 8; focusWidth: 0; borderColor: ${hex(fill)}; background: ${hex(fill)}")

         case _ =>
            ()

      root match
         case container: Container =>
            if !container.getContainerListeners.contains(Adopting) then container.addContainerListener(Adopting)
            container.getComponents.foreach(adopt)

         case _ =>
            ()

   def field(placeholder: String): TextField =
      new TextField:
         font = PanelStyle.uiFont(15f)
         peer.setMargin(Insets(6, 8, 6, 4))
         peer.putClientProperty("JTextField.placeholderText", placeholder)
         peer.putClientProperty("FlatLaf.style", fieldStyle(12))

   def button(lucide: LucideIcon, hint: String): Button =
      new Button:
         styled(this, lucide, hint)

   def toggle(lucide: LucideIcon, hint: String): ToggleButton =
      new ToggleButton:
         styled(this, lucide, hint)

   def styled(button: AbstractButton, lucide: LucideIcon, hint: String): Unit =
      button.icon      = lucide.icon(16, tint)
      button.tooltip   = hint
      button.focusable = false
      button.margin    = Insets(3, 3, 3, 3)
      button.peer.putClientProperty("JButton.buttonType", "toolBarButton")
      button.peer.putClientProperty("FlatLaf.style", "arc: 8")

   def buttons(contents: AbstractButton*): FlowPanel =
      new FlowPanel(FlowPanel.Alignment.Right)(contents*):
         opaque = false
         hGap   = 2
         vGap   = 0

   def scroll(view: Component): ScrollPane =
      new ScrollPane(view):
         border                    = Swing.EmptyBorder
         opaque                    = false
         peer.getViewport.setOpaque(false)
         horizontalScrollBarPolicy = ScrollPane.BarPolicy.Never

   def placeholder(text: String): Label =
      new Label(text):
         foreground          = dim
         font                = PanelStyle.uiFont(14f)
         horizontalAlignment = Alignment.Center
         verticalAlignment   = Alignment.Top
         border              = Swing.EmptyBorder(24, 8, 0, 8)

   private object Adopting extends ContainerAdapter:
      override def componentAdded(event: ContainerEvent): Unit =
         adopt(event.getChild)

   def hex(color: Color): String =
      f"#${color.getRGB & 0xffffff}%06x"
