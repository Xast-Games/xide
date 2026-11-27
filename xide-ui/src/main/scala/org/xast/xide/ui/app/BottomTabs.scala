package org.xast.xide.ui.app

import javax.swing.BorderFactory

import scala.swing.{Component, Label, TabbedPane}
import scala.util.control.NonFatal

import org.xast.xide.core.log.Log
import org.xast.xide.plugin.{BottomTab, XideHost}
import org.xast.xide.ui.utils.XideStyle

final class BottomTabs extends TabbedPane:

   private val style = XideStyle.getCurrent()

   font = style.uiFont
   border = BorderFactory.createMatteBorder(1, 0, 0, 0, style.shiftAccent(-0.25f))

   def open(tabs: List[BottomTab], host: XideHost): Unit =
      tabs.foreach: tab =>
         pages += new TabbedPane.Page(tab.title, create(tab, host))

   private def create(tab: BottomTab, host: XideHost): Component =
      try
         tab.create(host)
      catch
         case NonFatal(e) =>
            Log.error(s"Cannot create the `${tab.title}` panel", e)
            new Label(s"${tab.title} failed to start, see the log")
