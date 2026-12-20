package org.xast.xide.kebab_plugin

import scala.util.control.NonFatal

import org.xast.kebab.embed.Embedding
import org.xast.xide.core.app.ToolId
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.LucideIcon
import org.xast.xide.plugin.{Contribution, PluginId, SideBarTool, ToolKind, XidePlugin}

class KebabPlugin extends XidePlugin:

   KebabLogs.start()

   private val warmUp = Thread(() => prepare(), "Kebab-OpenGL")
   warmUp.setDaemon(true)
   warmUp.start()

   override def id: PluginId = PluginId("kebab")

   override def name: String = "Kebab"

   override def contributions: List[Contribution] = List(
      Contribution.FileType(SceneProvider),
      Contribution.FileType(ModelPreviewProvider),
      Contribution.Menu(SceneCommands.menu),
      Contribution.Tool(SideBarTool(
         id    = ToolId("kebab-outliner"),
         title = "Outliner",
         icon  = LucideIcon.ListTree,
         kind  = ToolKind.Panel(host => ScenePanel(host, _.outliner)),
         order = 3,
      )),
      Contribution.Tool(SideBarTool(
         id    = ToolId("kebab-inspector"),
         title = "Inspector",
         icon  = LucideIcon.SlidersHorizontal,
         kind  = ToolKind.Panel(host => ScenePanel(host, _.inspector)),
         order = 4,
      )),
   )

   private def prepare(): Unit =
      try Embedding.prepare()
      catch
         case NonFatal(e) => Log.error("Cannot set up OpenGL for Kebab", e)
