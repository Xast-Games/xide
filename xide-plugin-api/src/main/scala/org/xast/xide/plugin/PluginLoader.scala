package org.xast.xide.plugin

import java.util.ServiceConfigurationError
import java.util.ServiceLoader

import scala.collection.mutable
import scala.util.control.NonFatal

import org.xast.xide.core.log.Log

object PluginLoader:

   private val maxErrors: Int = 100

   def load(): List[XidePlugin] =
      load(ServiceLoader.load(classOf[XidePlugin]))

   def load(loader: ServiceLoader[XidePlugin]): List[XidePlugin] =
      val providers = loader.stream().iterator()
      val plugins = mutable.ListBuffer.empty[XidePlugin]
      var more = true
      var errors = 0

      while more && errors < maxErrors do
         try
            if providers.hasNext then
               val provider = providers.next()

               create(provider.`type`.getName, provider.get()).foreach: plugin =>
                  if plugins.exists(_.id == plugin.id) then
                     Log.error(s"Plugin `${plugin.id.value}` is already loaded, ${provider.`type`.getName} is skipped")
                  else
                     plugins += plugin
            else
               more = false
         catch
            case e: (ServiceConfigurationError | LinkageError) =>
               Log.error("Cannot load a plugin", e)
               errors += 1
            case NonFatal(e) =>
               Log.error("Cannot load plugins", e)
               more = false

      plugins.toList

   private def create(name: String, plugin: => XidePlugin): Option[XidePlugin] =
      try
         val created = plugin
         val _ = created.contributions
         Some(created)
      catch
         case e: LinkageError =>
            Log.error(s"Cannot load plugin $name", e)
            None
         case NonFatal(e) =>
            Log.error(s"Cannot load plugin $name", e)
            None
