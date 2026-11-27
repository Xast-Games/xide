package org.xast.xide.search_plugin

import scala.swing.BorderPanel

import org.xast.xide.core.app.ToolId
import org.xast.xide.core.utils.LucideIcon
import org.xast.xide.plugin.{Contribution, PluginId, SideBarTool, ToolKind, XidePlugin}

class SearchPlugin extends XidePlugin:

   override def id: PluginId = PluginId("search")

   override def name: String = "Search"

   override def contributions: List[Contribution] = List(
      Contribution.Tool(SideBarTool(
         id    = ToolId("search"),
         title = "Search..",
         icon  = LucideIcon.Search,
         kind  = ToolKind.Panel(_ => new BorderPanel),
         order = 1,
      ))
   )
