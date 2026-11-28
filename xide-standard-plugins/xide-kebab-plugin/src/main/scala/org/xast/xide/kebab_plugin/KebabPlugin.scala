package org.xast.xide.kebab_plugin

import scala.util.control.NonFatal

import org.xast.kebab.embed.ModelPreview
import org.xast.xide.core.log.Log
import org.xast.xide.plugin.{Contribution, PluginId, XidePlugin}

class KebabPlugin extends XidePlugin:

   private val warmUp = Thread(() => prepare(), "Kebab-OpenGL")
   warmUp.setDaemon(true)
   warmUp.start()

   override def id: PluginId = PluginId("kebab")

   override def name: String = "Kebab"

   override def contributions: List[Contribution] = List(
      Contribution.FileType(ModelPreviewProvider)
   )

   private def prepare(): Unit =
      try ModelPreview.prepare()
      catch
         case NonFatal(e) => Log.error("Cannot set up OpenGL for Kebab", e)
