package org.xast.xide.rc_plugin

import scala.swing.BorderPanel

import org.xast.xide.core.app.ToolId
import org.xast.xide.core.utils.LucideIcon
import org.xast.xide.plugin.{Contribution, PluginId, SideBarTool, ToolKind, XidePlugin}

class ResourceCenterPlugin extends XidePlugin:

   override def id: PluginId = PluginId("resource-center")

   override def name: String = "Resource Center"

   override def contributions: List[Contribution] = List(
      Contribution.Tool(SideBarTool(
         id    = ToolId("resource-center"),
         title = "Resource Center",
         icon  = LucideIcon.Boxes,
         kind  = ToolKind.Panel(_ => new BorderPanel),
         order = 2,
      ))
   )
