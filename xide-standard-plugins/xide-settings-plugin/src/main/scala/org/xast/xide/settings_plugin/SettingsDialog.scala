package org.xast.xide.settings_plugin

import java.awt.{BorderLayout, Dimension, Font, Rectangle}
import java.awt.event.{ComponentAdapter, ComponentEvent, WindowAdapter, WindowEvent}
import javax.swing.{JPanel, Scrollable, WindowConstants}

import scala.swing.{Alignment, BorderPanel, BoxPanel, Component, Dialog, Label, ListView, Orientation, ScrollPane, Swing}
import scala.swing.event.{ButtonClicked, SelectionChanged, ValueChanged}

import org.xast.xide.core.config.XideConfig
import org.xast.xide.core.utils.{LucideIcon, discard}
import org.xast.xide.plugin.{Subscription, XideHost}
import org.xast.xide.ui.components.{PanelStyle, ToolPanel}
import org.xast.xide.ui.utils.XideStyle

final class SettingsDialog(host: XideHost) extends Dialog(host.window):

   private val groups = host.settings.filter(_.settings.nonEmpty)
   private val rows = groups.flatMap(group => group.settings.map(setting => SettingRow(group.title, setting, host)))
   private val headers = groups.map(group => group.title -> header(group.title)).toMap

   private val query = PanelStyle.field("Search settings")
   private val openToml = PanelStyle.button(LucideIcon.FileCog, "Open xide.toml")
   private val nothing = new Label("No settings match"):
      foreground       = PanelStyle.dim
      font             = PanelStyle.uiFont(15f)
      border           = Swing.EmptyBorder(24, 4, 0, 0)
      xLayoutAlignment = 0.0

   private val sections = new ListView(groups.map(_.title)):
      font = PanelStyle.uiFont(15f)
      fixedCellHeight = 34
      opaque = false
      peer.putClientProperty("FlatLaf.style", "selectionArc: 8; selectionInsets: 0,0,0,0")
      renderer = new ListView.AbstractRenderer[String, Label](new Label):
         component.horizontalAlignment = Alignment.Left
         component.border = Swing.EmptyBorder(0, 12, 0, 12)

         override def configure(list: ListView[?], selected: Boolean, focused: Boolean, title: String, index: Int): Unit =
            component.text = title
            component.font = list.font

   private val list = new BoxPanel(Orientation.Vertical):
      opaque = false

   private val page = new Page:
      layout(list) = BorderPanel.Position.North

   private val scroll = PanelStyle.scroll(page)

   private val panel = new ToolPanel("Settings"):
      subtitle = host.configFile.toString
      actions(openToml)
      content = new BorderPanel:
         opaque = false
         layout(new BorderPanel:
            opaque = false
            border = Swing.EmptyBorder(6, 0, 10, 0)
            layout(query) = BorderPanel.Position.Center
         ) = BorderPanel.Position.North
         layout(scroll) = BorderPanel.Position.Center

   private val subscription: Subscription = host.onConfigChanged(show)

   title    = "Settings"
   modal    = false
   contents = new BorderPanel:
      layout(new BorderPanel:
         border        = Swing.EmptyBorder(52, 10, 10, 6)
         preferredSize = Dimension(210, 0)
         layout(sections) = BorderPanel.Position.Center
      ) = BorderPanel.Position.West
      layout(panel) = BorderPanel.Position.Center
   size = Dimension(1000, 700)

   scroll.peer.getVerticalScrollBar.setUnitIncrement(24)
   scroll.peer.getViewport.addComponentListener(new ComponentAdapter:
      override def componentResized(event: ComponentEvent): Unit = page.revalidate()
   )

   peer.setDefaultCloseOperation(WindowConstants.DISPOSE_ON_CLOSE)
   peer.addWindowListener(new WindowAdapter:
      override def windowOpened(event: WindowEvent): Unit =
         discard(query.requestFocusInWindow())
         Swing.onEDT(scroll.peer.getVerticalScrollBar.setValue(0))

      override def windowClosed(event: WindowEvent): Unit = subscription.close()
   )

   listenTo(query, openToml, sections.selection)
   reactions += {
      case ValueChanged(`query`)        => filter()
      case ButtonClicked(`openToml`)    => host.openFile(host.configFile)
      case SelectionChanged(`sections`) => sections.selection.items.headOption.foreach(reveal)
   }

   filter()
   setLocationRelativeTo(host.window)

   private def show(config: XideConfig): Unit =
      rows.foreach(_.show(config))

   private def filter(): Unit =
      val words = query.text.toLowerCase.split("\\s+").toList.filter(_.nonEmpty)
      val shown = rows.filter(_.matches(words))

      list.contents.clear()
      groups.foreach: group =>
         val inGroup = shown.filter(_.group == group.title)
         if inGroup.nonEmpty then
            list.contents += headers(group.title)
            list.contents ++= inGroup

      if shown.isEmpty then list.contents += nothing

      list.revalidate()
      list.repaint()

   private def reveal(title: String): Unit =
      headers.get(title).filter(_.showing).foreach: header =>
         val bounds = header.bounds
         page.peer.scrollRectToVisible(Rectangle(0, bounds.y, 1, scroll.peer.getViewport.getHeight))

   private def header(title: String): Label =
      new Label(title):
         font                = XideStyle.getCurrent().uiFont.deriveFont(Font.BOLD, 17f)
         horizontalAlignment = Alignment.Left
         border              = Swing.EmptyBorder(18, 4, 6, 0)
         xLayoutAlignment    = 0.0

private class Page extends BorderPanel:

   override lazy val peer: JPanel = new JPanel(BorderLayout()) with SuperMixin with Scrollable:
      override def getPreferredScrollableViewportSize: Dimension = getPreferredSize
      override def getScrollableUnitIncrement(visible: Rectangle, orientation: Int, direction: Int): Int = 24
      override def getScrollableBlockIncrement(visible: Rectangle, orientation: Int, direction: Int): Int = (visible.height - 48).max(24)
      override def getScrollableTracksViewportWidth: Boolean = true
      override def getScrollableTracksViewportHeight: Boolean = false

   opaque = false

object SettingsDialog:

   private var current: Option[SettingsDialog] = None

   def show(host: XideHost): Unit =
      current.filter(_.peer.isDisplayable) match
         case Some(dialog) =>
            dialog.peer.toFront()

         case None =>
            val dialog = SettingsDialog(host)
            current = Some(dialog)
            dialog.open()
