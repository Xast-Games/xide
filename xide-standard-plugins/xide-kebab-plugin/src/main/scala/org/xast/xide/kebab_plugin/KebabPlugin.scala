package org.xast.xide.kebab_plugin

import scala.util.control.NonFatal

import org.xast.kebab.embed.ModelPreview
import org.xast.xide.core.app.ToolId
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.LucideIcon
import org.xast.xide.plugin.{Contribution, PluginId, SideBarTool, ToolKind, XidePlugin}

class KebabPlugin extends XidePlugin:

   private val warmUp = Thread(() => prepare(), "Kebab-OpenGL")
   warmUp.setDaemon(true)
   warmUp.start()

   override def id: PluginId = PluginId("kebab")

   override def name: String = "Kebab"

   override def contributions: List[Contribution] = List(
      Contribution.FileType(SceneProvider),
      Contribution.FileType(ModelPreviewProvider),
      Contribution.Tool(SideBarTool(
         id    = ToolId("kebab-outliner"),
         title = "Outliner",
         icon  = LucideIcon.ListTree,
         kind  = ToolKind.Panel(host => OutlinerPanel(host)),
         order = 3,
      )),
   )

   private def prepare(): Unit =
      try ModelPreview.prepare()
      catch
         case NonFatal(e) => Log.error("Cannot set up OpenGL for Kebab", e)
