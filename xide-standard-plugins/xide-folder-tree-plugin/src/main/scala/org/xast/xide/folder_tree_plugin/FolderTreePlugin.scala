package org.xast.xide.folder_tree_plugin

import org.xast.xide.core.app.ToolId
import org.xast.xide.core.utils.LucideIcon
import org.xast.xide.plugin.{Contribution, PluginId, SideBarTool, ToolKind, XidePlugin}

class FolderTreePlugin extends XidePlugin:

   override def id: PluginId = PluginId("folder-tree")

   override def name: String = "Folder Tree"

   override def contributions: List[Contribution] = List(
      Contribution.Tool(SideBarTool(
         id          = ToolId("folder-tree"),
         title       = "Project tree",
         icon        = LucideIcon.FolderTree,
         kind        = ToolKind.Panel(host => FolderTreePanel(host)),
         order       = 0,
         openAtStart = true,
      )),
      Contribution.Settings(FolderTreeSettings.group),
   )
