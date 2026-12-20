package org.xast.xide.core.app

import java.nio.file.Path

import org.xast.xide.core.Workspace
import org.xast.xide.core.config.XideConfig
import org.xast.xide.core.diagnostic.Problems
import org.xast.xide.core.workspace.RecentWorkspaces

final case class AppModel(
   workspace: Workspace,
   recent: RecentWorkspaces,
   tabs: Vector[Tab] = Vector.empty,
   active: Option[TabId] = None,
   pending: Map[TabId, Path] = Map.empty,
   closing: Option[Closing] = None,
   sideBar: Option[ToolId] = None,
   bottomPanel: Boolean = true,
   problems: Problems = Problems.empty,
   config: XideConfig = XideConfig.empty,
   configFile: Option[Path] = None,
   nextId: Long = 0,
):

   def tab(id: TabId): Option[Tab] =
      tabs.find(_.id == id)

   def tabOf(file: Path): Option[Tab] =
      tabs.find(_.file == file)

   def activeTab: Option[Tab] =
      active.flatMap(tab)

   def mapWorkspace(f: Workspace => Workspace): AppModel =
      copy(workspace = f(workspace))

   def mapRecent(f: RecentWorkspaces => RecentWorkspaces): AppModel =
      copy(recent = f(recent))

   def mapPending(f: Map[TabId, Path] => Map[TabId, Path]): AppModel =
      copy(pending = f(pending))

   def mapClosing(f: Option[Closing] => Option[Closing]): AppModel =
      copy(closing = f(closing))

   def moveTab(id: TabId, to: Int): AppModel =
      tabs.find(_.id == id).fold(this): tab =>
         val rest = tabs.filterNot(_.id == id)
         copy(tabs = rest.patch(to.max(0).min(rest.size), Seq(tab), 0))

   def mapTab(id: TabId)(f: Tab => Tab): AppModel =
      copy(tabs = tabs.map(tab => if tab.id == id then f(tab) else tab))

   def withoutTab(id: TabId): AppModel =
      val index = tabs.indexWhere(_.id == id)
      val left = tabs.filterNot(_.id == id)

      val newActive =
         if active.contains(id) then
            left.lift(index).orElse(left.lastOption).map(_.id)
         else
            active

      copy(tabs = left, active = newActive)

final case class Tab(
   id: TabId,
   file: Path,
   dirty: Boolean,
)

final case class TabId(value: Long)

final case class ToolId(value: String)

enum Closing:
   case One(tab: TabId)
   case Quit(left: List[TabId])

   def current: Option[TabId] = this match
      case One(tab)   => Some(tab)
      case Quit(left) => left.headOption
