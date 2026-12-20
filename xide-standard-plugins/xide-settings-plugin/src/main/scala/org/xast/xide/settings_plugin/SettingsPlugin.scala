package org.xast.xide.settings_plugin

import java.awt.event.KeyEvent.VK_COMMA

import org.xast.xide.core.app.ToolId
import org.xast.xide.core.utils.LucideIcon
import org.xast.xide.plugin.{Command, CommandId, Contribution, Keys, MenuEntry, PluginId, SideBarTool, ToolKind, ToolPlacement, XidePlugin}

class SettingsPlugin extends XidePlugin:

   override def id: PluginId = PluginId("settings")

   override def name: String = "Settings"

   override def contributions: List[Contribution] = List(
      Contribution.Tool(SideBarTool(
         id        = ToolId("settings"),
         title     = "Settings",
         icon      = LucideIcon.Cog,
         kind      = ToolKind.Action(SettingsDialog.show),
         placement = ToolPlacement.Bottom,
      )),
      Contribution.Menu(List(MenuEntry.Item(Command(
         id    = CommandId("settings.open"),
         title = "Settings...",
         keys  = Some(Keys.ctrl(VK_COMMA)),
         run   = SettingsDialog.show,
      )))),
   )
