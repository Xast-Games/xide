package org.xast.xide.ui.keymap

import javax.swing.KeyStroke

import scala.jdk.CollectionConverters.*

import org.xast.xide.core.config.{ConfigValue, XideConfig}
import org.xast.xide.core.log.Log
import org.xast.xide.plugin.CommandId

object KeymapConfig:

   final val section: String = "keymap"

   def overrides(config: XideConfig): Map[CommandId, Option[KeyStroke]] =
      val fields = Option(config).flatMap(c => Option(c.getFields)).flatMap(f => Option(f.get(section)))

      fields.fold(Map.empty)(_.asScala.toMap.flatMap((key, field) =>
         val id = key.stripPrefix("\"").stripSuffix("\"")

         field.getValue match
            case text: ConfigValue.StringValue if text.value.isBlank =>
               Some(CommandId(id) -> None)

            case text: ConfigValue.StringValue =>
               Keys.parse(text.value) match
                  case Some(stroke) =>
                     Some(CommandId(id) -> Some(stroke))
                  case None =>
                     Log.error(s"Keymap: `${text.value}` for `$id` is not a key, write it like \"control shift S\"")
                     None

            case _ =>
               Log.error(s"Keymap: the value for `$id` must be a string like \"control shift S\"")
               None
      ))
