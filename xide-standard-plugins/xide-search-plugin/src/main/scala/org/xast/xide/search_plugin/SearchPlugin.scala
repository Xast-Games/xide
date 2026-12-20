package org.xast.xide.search_plugin

import java.awt.event.KeyEvent.VK_F

import scala.swing.Swing

import org.xast.xide.core.app.ToolId
import org.xast.xide.core.utils.LucideIcon
import org.xast.xide.plugin.{Command, CommandId, Contribution, Keys, MenuEntry, PluginId, SideBarTool, ToolKind, XideHost, XidePlugin}

class SearchPlugin extends XidePlugin:

   private val toolId = ToolId("search")
   private var panel: Option[SearchPanel] = None

   override def id: PluginId = PluginId("search")

   override def name: String = "Search"

   override def contributions: List[Contribution] = List(
      Contribution.Tool(SideBarTool(
         id    = toolId,
         title = "Search",
         icon  = LucideIcon.Search,
         kind  = ToolKind.Panel(create),
         order = 1,
      )),
      Contribution.Menu(List(MenuEntry.Item(Command(
         id    = CommandId("search.inFiles"),
         title = "Find in files",
         keys  = Some(Keys.ctrlShift(VK_F)),
         run   = find,
      )))),
      Contribution.Settings(SearchSettings.group),
   )

   private def create(host: XideHost): SearchPanel =
      val created = SearchPanel(host)
      panel = Some(created)
      created

   private def find(host: XideHost): Unit =
      host.showTool(toolId)
      Swing.onEDT(panel.foreach(_.focusQuery()))
