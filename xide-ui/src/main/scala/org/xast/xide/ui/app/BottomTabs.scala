package org.xast.xide.ui.app

import java.awt.{Color, Insets}

import scala.swing.{Button, Component, FlowPanel, Label, Swing, TabbedPane}
import scala.util.control.NonFatal

import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.{LucideIcon, discard}
import org.xast.xide.plugin.{BottomTab, XideHost}
import org.xast.xide.ui.utils.XideStyle

final class BottomTabs(hide: () => Unit) extends TabbedPane:

   private val style = XideStyle.getCurrent()

   private val hideButton = new Button(""):
      icon        = LucideIcon.X.icon(16, if style.isDarkTheme then Color.LIGHT_GRAY else Color.DARK_GRAY)
      tooltip     = "Hide the panel (Ctrl+J)"
      margin      = Insets(4, 4, 4, 4)
      focusable   = false
      reactions += { case scala.swing.event.ButtonClicked(_) => hide() }

   font = style.uiFont
   border = Swing.MatteBorder(1, 0, 0, 0, style.shiftAccent(-0.25f))
   peer.putClientProperty("JTabbedPane.trailingComponent", new FlowPanel(FlowPanel.Alignment.Right)(hideButton):
      opaque = false
      vGap = 0
   .peer)

   def open(tabs: List[BottomTab], host: XideHost): Unit =
      tabs.foreach: tab =>
         val page = new TabbedPane.Page(tab.title, create(tab, host))
         pages += page

         tab.label.foreach: label =>
            def show(): Unit =
               try
                  page.title = label.text(host)
               catch
                  case NonFatal(e) => Log.error(s"Cannot update the `${tab.title}` tab", e)

            show()
            discard(label.onChange(host, () => show()))

   private def create(tab: BottomTab, host: XideHost): Component =
      try
         tab.create(host)
      catch
         case NonFatal(e) =>
            Log.error(s"Cannot create the `${tab.title}` panel", e)
            new Label(s"${tab.title} failed to start, see the log")
