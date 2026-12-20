package org.xast.xide.core.workspace

import java.nio.file.Path

import scala.util.Try

import org.xast.xide.core.Workspace
import org.xast.xide.core.Workspace.PathKind

final case class RecentWorkspaces(items: Vector[Workspace]):

   def add(workspace: Workspace): RecentWorkspaces = workspace match
      case Workspace.Directory(_) 
         | Workspace.ExistingFile(_) =>
            RecentWorkspaces((workspace +: items.filterNot(_ == workspace)).take(RecentWorkspaces.max))

      case Workspace.NewFile(_) | Workspace.Blank | Workspace.Combined(_) => this

   def latestFolder: Option[Workspace] =
      items.collectFirst { case folder @ Workspace.Directory(_) => folder }

   def toLines: Vector[String] = items.flatMap(_.path).map(_.toString)

object RecentWorkspaces:

   final val max: Int = 20

   val empty: RecentWorkspaces = RecentWorkspaces(Vector.empty)

   def fromLines(lines: Seq[String], kindOf: Path => PathKind): RecentWorkspaces =
      val workspaces = lines.toVector
         .map(_.trim)
         .filter(_.nonEmpty)
         .flatMap(line => Try(Workspace.normalize(Path.of(line))).toOption)
         .map(path => Workspace.of(path, kindOf(path)))
         .filterNot(_.isInstanceOf[Workspace.NewFile])
         .distinct
         .take(max)

      RecentWorkspaces(workspaces)
