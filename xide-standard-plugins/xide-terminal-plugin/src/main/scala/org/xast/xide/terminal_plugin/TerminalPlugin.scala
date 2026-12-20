package org.xast.xide.terminal_plugin

import org.xast.xide.plugin.{BottomTab, Contribution, PluginId, XidePlugin}

class TerminalPlugin extends XidePlugin:

   override def id: PluginId = PluginId("terminal")

   override def name: String = "Terminal"

   override def contributions: List[Contribution] = List(
      Contribution.BottomPanel(
         BottomTab("Terminal", host => TerminalView(host))
      ),
      Contribution.Settings(TerminalSettings.group),
   )
