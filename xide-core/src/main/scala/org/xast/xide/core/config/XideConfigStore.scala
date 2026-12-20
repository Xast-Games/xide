package org.xast.xide.core.config

import java.nio.file.{Files, Path, StandardCopyOption}

import scala.util.control.NonFatal

import org.xast.xide.core.log.Log

final class XideConfigStore(val file: Path):

   def load(): XideConfig =
      if Files.exists(file) then read() else create()

   def save(config: XideConfig): Unit =
      try
         val original = if Files.exists(file) then Files.readString(file) else ""
         val temporary = file.resolveSibling(s"${file.getFileName}.tmp")

         val _ = Files.createDirectories(file.getParent)
         val _ = Files.writeString(temporary, XideConfig.merge(original, config))
         val _ = Files.move(temporary, file, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
      catch
         case NonFatal(e) => Log.error(s"Cannot save config `$file`", e)

   private def read(): XideConfig =
      try
         XideConfig.parse(Files.readString(file)) match
            case Right((config, problems)) =>
               problems.foreach(Log.error)
               config

            case Left(problem) =>
               Log.error(s"Cannot read config `$file`, using an empty one: $problem")
               XideConfig.empty
      catch
         case NonFatal(e) =>
            Log.error(s"Cannot read config `$file`, using an empty one", e)
            XideConfig.empty

   private def create(): XideConfig =
      Log.warn("Current config doesn't exist. Creating empty one...")

      try
         val _ = Files.createDirectories(file.getParent)
         val _ = Files.writeString(file, "")
      catch
         case NonFatal(e) => Log.error(s"Failed to create config file `$file`", e)

      XideConfig.empty
