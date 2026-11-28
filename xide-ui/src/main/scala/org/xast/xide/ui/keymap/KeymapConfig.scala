package org.xast.xide.ui.keymap

import javax.swing.KeyStroke

import org.xast.xide.core.config.{ConfigValue, XideConfig}
import org.xast.xide.core.log.Log
import org.xast.xide.plugin.{CommandId, Keys}

object KeymapConfig:

   final val section: String = "keymap"

   def overrides(config: XideConfig): Map[CommandId, Option[KeyStroke]] =
      config
         .section(section)
         .flatMap((id, field) => field.value match
            case ConfigValue.Text(text) if text.isBlank =>
               Some(CommandId(id) -> None)

            case ConfigValue.Text(text) =>
               Keys.parse(text) match
                  case Some(stroke) =>
                     Some(CommandId(id) -> Some(stroke))
                  case None =>
                     Log.error(s"Keymap: `$text` for `$id` is not a key, write it like \"control shift S\"")
                     None

            case _ =>
               Log.error(s"Keymap: the value for `$id` must be a string like \"control shift S\"")
               None
         )
