package org.xast.xide.settings_plugin

import org.xast.xide.core.app.ToolId
import org.xast.xide.core.utils.LucideIcon
import org.xast.xide.plugin.{Contribution, PluginId, SideBarTool, ToolKind, ToolPlacement, XidePlugin}

class SettingsPlugin extends XidePlugin:

   override def id: PluginId = PluginId("settings")

   override def name: String = "Settings"

   override def contributions: List[Contribution] = List(
      Contribution.Tool(SideBarTool(
         id        = ToolId("settings"),
         title     = "Settings",
         icon      = LucideIcon.Cog,
         kind      = ToolKind.Action(host => SettingsDialog(host.window).setVisible(true)),
         placement = ToolPlacement.Bottom,
      ))
   )
