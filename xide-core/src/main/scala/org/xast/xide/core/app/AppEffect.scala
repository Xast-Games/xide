package org.xast.xide.core.app

import java.nio.file.Path

import org.xast.xide.core.config.XideConfig
import org.xast.xide.core.diagnostic.TextPosition
import org.xast.xide.core.editor.Intent
import org.xast.xide.core.workspace.RecentWorkspaces

enum AppEffect:
   case OpenSession(id: TabId, file: Path)
   case HandleIntent(id: TabId, intent: Intent)
   case Reveal(id: TabId, at: TextPosition)
   case DisposeSession(id: TabId)
   case AskUnsaved(tab: TabId, file: Path)
   case SaveRecent(recent: RecentWorkspaces)
   case Check(file: Path, trigger: CheckTrigger)
   case WriteConfig(config: XideConfig)
   case LoadConfig
   case ReportError(message: String)
   case Exit

enum CheckTrigger:
   case Opened
   case Saved

type Effectful[T] = (T, List[AppEffect])

object Effectful:

   def pure[T](value: T): Effectful[T] = (value, List.empty)
