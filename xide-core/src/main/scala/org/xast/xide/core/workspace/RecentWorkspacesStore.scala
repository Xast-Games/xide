package org.xast.xide.core.workspace

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

import org.xast.xide.core.Workspace
import org.xast.xide.core.log.Log

final class RecentWorkspacesStore(file: Path):

   def load(): RecentWorkspaces =
      try
         if Files.exists(file) then
            RecentWorkspaces.fromLines(Files.readAllLines(file).asScala.toSeq, Workspace.kindOf)
         else
            RecentWorkspaces.empty
      catch
         case NonFatal(e) =>
            Log.error(s"Cannot read recent workspaces from `$file`", e)
            RecentWorkspaces.empty

   def save(recent: RecentWorkspaces): Unit =
      try
         val _ = Files.createDirectories(file.getParent)
         val _ = Files.write(file, recent.toLines.asJava)
      catch
         case NonFatal(e) => Log.error(s"Cannot save recent workspaces to `$file`", e)

object RecentWorkspacesStore:

   final val fileName: String = "recent.txt"
