package org.xast.xide.core.utils

import java.nio.file.Path

import org.xast.xide.core.config.XideConfig

object XideDirs:

   def config: Path = configFor(
      os   = System.getProperty("os.name"),
      home = System.getProperty("user.home"),
      env  = name => Option(System.getenv(name)),
   )

   def cache: Path = cacheFor(
      os   = System.getProperty("os.name"),
      home = System.getProperty("user.home"),
      env  = name => Option(System.getenv(name)),
   )

   def configFor(os: String, home: String, env: String => Option[String]): Path =
      val name = os.toLowerCase

      val base =
         if name.contains("win") then
            Path.of(env("APPDATA").getOrElse(home))
         else if name.contains("mac") then
            Path.of(home, "Library", "Application Support")
         else
            env("XDG_CONFIG_HOME").filterNot(_.isBlank).fold(Path.of(home, ".config"))(Path.of(_))

      base.resolve(XideConfig.folderName)

   def cacheFor(os: String, home: String, env: String => Option[String]): Path =
      val name = os.toLowerCase

      val base =
         if name.contains("win") then
            Path.of(env("LOCALAPPDATA").getOrElse(home))
         else if name.contains("mac") then
            Path.of(home, "Library", "Caches")
         else
            env("XDG_CACHE_HOME").filterNot(_.isBlank).fold(Path.of(home, ".cache"))(Path.of(_))

      base.resolve(XideConfig.folderName)
