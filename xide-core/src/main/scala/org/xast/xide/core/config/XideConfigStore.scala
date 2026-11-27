package org.xast.xide.core.config

import java.nio.file.{Files, Path}

import scala.util.control.NonFatal

import org.xast.xide.core.log.Log

final class XideConfigStore(file: Path):

   def load(): XideConfig =
      if Files.exists(file) then read() else create()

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
