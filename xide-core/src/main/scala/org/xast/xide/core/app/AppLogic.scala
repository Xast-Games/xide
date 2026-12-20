package org.xast.xide.core.app

import java.nio.file.Path

import org.xast.xide.core.Workspace
import org.xast.xide.core.app.AppEvent.*
import org.xast.xide.core.config.XideConfig
import org.xast.xide.core.editor.{EditorError, Intent}
import org.xast.xide.core.utils.*
import org.xast.xide.core.workspace.RecentWorkspaces

object AppLogic:

   def init(
      workspace: Workspace,
      recent: RecentWorkspaces,
      sideBar: Option[ToolId] = None,
      config: XideConfig = XideConfig.empty,
      configFile: Option[Path] = None,
   ): Effectful[AppModel] =
      val initial = AppModel(workspace, recent, sideBar = sideBar, config = config, configFile = configFile)

      val withFolder = workspace.directory.fold(initial)(dir =>
         initial |> addRecent(Workspace.Directory(dir))
      )

      val (next, effects) = workspace.files.foldLeft(Effectful.pure(withFolder)) {
         case ((model, effects), file) =>
            val (opened, newEffects) = model |> openFile(file)
            (opened, effects ++ newEffects)
      }

      (next, effects ++ followUps(initial, next))

   def update(model: AppModel, msg: AppEvent): Effectful[AppModel] =
      val (next, effects) = updateMsg(model, msg)

      (next, effects ++ followUps(model, next))

   def effectFailed(
      effect: AppEffect, 
      cause: Throwable,
   ): Option[AppEvent] = effect match
      case AppEffect.OpenSession(id, _) => 
         Some(SessionOpenFailed(id, EditorError(cause.toString)))

      case AppEffect.HandleIntent(id, intent) => 
         Some(IntentFinished(id, intent, Left(EditorError(cause.toString))))

      case AppEffect.AskUnsaved(tab, _) => 
         Some(UnsavedAnswered(tab, Answer.Cancel))

      case AppEffect.DisposeSession(_) 
         | AppEffect.SaveRecent(_) 
         | AppEffect.Check(_, _)
         | AppEffect.WriteConfig(_)
         | AppEffect.LoadConfig
         | AppEffect.Reveal(_, _)
         | AppEffect.ReportError(_) 
         | AppEffect.Exit => None

   private def updateMsg(model: AppModel, msg: AppEvent): Effectful[AppModel] = msg match
      case FileChosen(file, exists) =>
         model
            |> (_.mapWorkspace(_.withFile(file, exists)))
            |> openFile(file)

      case FolderChosen(dir) =>
         val newModel = model
            |> (_.mapWorkspace(_ => Workspace.Directory(dir)))
            |> addRecent(Workspace.Directory(dir))

         Effectful.pure(newModel)

      case RecentCleared =>
         Effectful.pure(model.mapRecent(_ => RecentWorkspaces.empty))

      case OpenFile(file, at) =>
         val (next, effects) = model |> openFile(file)
         val id = next.tabOf(file).map(_.id).orElse(next.pending.collectFirst { case (id, `file`) => id })

         (next, effects ++ at.zip(id).map((at, id) => AppEffect.Reveal(id, at)))

      case SessionOpened(id, onDisk) =>
         model.pending.get(id) match
            case Some(file) =>
               val newModel = model
                  |> addTab(id, file, dirty = !onDisk)
                  |> when(_ => onDisk, addRecent(Workspace.ExistingFile(file)))

               (newModel, Option.when(onDisk)(AppEffect.Check(file, CheckTrigger.Opened)).toList)

            case None if model.tab(id).isDefined =>
               Effectful.pure(model)

            case None =>
               (model, List(AppEffect.DisposeSession(id)))

      case SessionOpenFailed(id, error) =>
         model.pending.get(id) match
            case Some(file) =>
               (
                  model.mapPending(_ - id),
                  List(AppEffect.ReportError(s"Cannot open `$file`: ${error.message}")),
               )

            case None =>
               Effectful.pure(model)

      case DirtyChanged(id, dirty) =>
         Effectful.pure(model |> setDirty(id, dirty))

      case ToolClicked(id) =>
         Effectful.pure(model.copy(sideBar = Option.unless(model.sideBar.contains(id))(id)))

      case ToolShown(id) =>
         Effectful.pure(model.copy(sideBar = Some(id)))

      case TabSelected(id) =>
         Effectful.pure(model |> select(id))

      case TabMoved(id, to) =>
         Effectful.pure(model.moveTab(id, to))

      case BottomPanelShown(shown) =>
         Effectful.pure(model.copy(bottomPanel = shown))

      case CloseTab(id) =>
         model.tab(id) match
            case Some(tab) if model.closing.isEmpty && tab.dirty =>
               model |> askAbout(tab, Closing.One(id))

            case Some(_) if model.closing.isEmpty =>
               Effectful.pure(model |> removeTab(id))

            case _ =>
               Effectful.pure(model)

      case UnsavedAnswered(id, answer) =>
         model.tab(id).filter(_ => model |> isClosing(id)) match
            case Some(tab) =>
               answer match
                  case Answer.Save    => (model, List(saveTab(tab)))
                  case Answer.Discard => model |> continueClosing(tab)
                  case Answer.Cancel  => Effectful.pure(model |> stopClosing)

            case None =>
               Effectful.pure(model)

      case SaveAll =>
         (model, model.tabs.filter(_.dirty).map(saveTab).toList)

      case IntentRequested(intent) =>
         (model, model.activeTab.map(tab => AppEffect.HandleIntent(tab.id, intent)).toList)

      case IntentFinished(id, Intent.Save, Left(error)) =>
         model.tab(id) match
            case Some(tab) =>
               (
                  model |> when(isClosing(id), stopClosing),
                  List(AppEffect.ReportError(s"Cannot save `${tab.file}`: ${error.message}")),
               )

            case None =>
               Effectful.pure(model)

      case IntentFinished(id, Intent.Save, Right(_)) =>
         model.tab(id) match
            case Some(tab) =>
               val newModel = model
                  |> setDirty(id, dirty = false)
                  |> (_.mapWorkspace(_.fileSaved(tab.file)))
                  |> addRecent(Workspace.ExistingFile(tab.file))

               val check = Option.unless(model |> isQuitting)(AppEffect.Check(tab.file, CheckTrigger.Saved))
               val reload = Option.when(model.configFile.contains(tab.file))(AppEffect.LoadConfig)

               val (next, effects) =
                  if model |> isClosing(id) then newModel |> continueClosing(tab)
                  else Effectful.pure(newModel)

               (next, check.toList ++ reload.toList ++ effects)

            case None =>
               Effectful.pure(model)

      case IntentFinished(id, intent, Left(error)) =>
         model.tab(id) match
            case Some(tab) =>
               (model, List(AppEffect.ReportError(s"Cannot do $intent in `${tab.file}`: ${error.message}")))

            case None =>
               Effectful.pure(model)

      case IntentFinished(_, _, Right(_)) =>
         Effectful.pure(model)

      case CheckFinished(origin, Right(files)) =>
         Effectful.pure(model.copy(problems = model.problems.updated(origin, files)))

      case CheckFinished(origin, Left(error)) =>
         (model, List(AppEffect.ReportError(s"${origin.source} failed in `${origin.root}`: $error")))

      case SettingChanged(section, key, field) =>
         val config = model.config.updated(section, key, field)
         (model.copy(config = config), Option.when(config != model.config)(AppEffect.WriteConfig(config)).toList)

      case ConfigLoaded(config) =>
         Effectful.pure(model.copy(config = config))

      case QuitRequested =>
         if model.closing.isDefined then
            Effectful.pure(model)
         else
            model |> askNext(model.tabs.filter(_.dirty).map(_.id).toList)

   private def followUps(prev: AppModel, next: AppModel): List[AppEffect] =
      val closed = prev.tabs
         .filterNot(tab => next.tab(tab.id).isDefined)
         .map(tab => AppEffect.DisposeSession(tab.id))
         .toList

      val recent = Option.when(next.recent != prev.recent)(AppEffect.SaveRecent(next.recent))

      closed ++ recent

   private def openFile(file: Path)(model: AppModel): Effectful[AppModel] =
      model.tabOf(file) match
         case Some(tab) =>
            val existing = Workspace.ExistingFile(file)
            val newModel = model
               |> select(tab.id)
               |> when(_.recent.items.contains(existing), addRecent(existing))

            Effectful.pure(newModel)

         case None if model.pending.values.exists(_ == file) =>
            Effectful.pure(model)

         case None =>
            val id = TabId(model.nextId)
            val newModel = model.copy(
               pending = model.pending + (id -> file),
               nextId  = model.nextId + 1,
            )

            (newModel, List(AppEffect.OpenSession(id, file)))

   private def addTab(id: TabId, file: Path, dirty: Boolean)(model: AppModel): AppModel =
      model.copy(
         tabs    = model.tabs :+ Tab(id, file, dirty),
         pending = model.pending - id,
      ) |> select(id)

   private def removeTab(id: TabId)(model: AppModel): AppModel =
      model.withoutTab(id)

   private def select(id: TabId)(model: AppModel): AppModel =
      model |> unless(m => m.active.contains(id) || m.tab(id).isEmpty, _.copy(active = Some(id)))

   private def setDirty(id: TabId, dirty: Boolean)(model: AppModel): AppModel =
      model |> unless(_.tab(id).forall(_.dirty == dirty), _.mapTab(id)(_.copy(dirty = dirty)))

   private def addRecent(workspace: Workspace)(model: AppModel): AppModel =
      model.mapRecent(_.add(workspace))

   private def saveTab(tab: Tab): AppEffect =
      AppEffect.HandleIntent(tab.id, Intent.Save)

   private def isClosing(id: TabId)(model: AppModel): Boolean =
      model.closing.flatMap(_.current).contains(id)

   private def isQuitting(model: AppModel): Boolean =
      model.closing.exists:
         case Closing.Quit(_) => true
         case Closing.One(_)  => false

   private def stopClosing(model: AppModel): AppModel =
      model.mapClosing(_ => None)

   private def askAbout(tab: Tab, closing: Closing)(model: AppModel): Effectful[AppModel] =
      val newModel = model
         |> select(tab.id)
         |> (_.mapClosing(_ => Some(closing)))

      (newModel, List(AppEffect.AskUnsaved(tab.id, tab.file)))

   private def continueClosing(tab: Tab)(model: AppModel): Effectful[AppModel] =
      model.closing match
         case Some(Closing.One(_)) =>
            Effectful.pure(model |> stopClosing |> removeTab(tab.id))

         case Some(Closing.Quit(left)) =>
            model |> askNext(left.drop(1))

         case None =>
            Effectful.pure(model)

   private def askNext(left: List[TabId])(model: AppModel): Effectful[AppModel] =
      val waiting = left.filter(id => model.tab(id).exists(_.dirty))

      waiting.headOption.flatMap(model.tab) match
         case Some(tab) =>
            model |> askAbout(tab, Closing.Quit(waiting))

         case None =>
            val disposals = model.tabs.map(tab => AppEffect.DisposeSession(tab.id)).toList

            (model |> stopClosing, disposals :+ AppEffect.Exit)
