package org.xast.xide.logs_plugin

import scala.swing.Component

import org.xast.xide.plugin.{BottomTab, Contribution, PluginId, XidePlugin}

class LogsPlugin extends XidePlugin:

   override def id: PluginId = PluginId("logs")

   override def name: String = "Logs"

   override def contributions: List[Contribution] = List(
      Contribution.BottomPanel(BottomTab("Logs", _ => Component.wrap(LogsView())))
   )
