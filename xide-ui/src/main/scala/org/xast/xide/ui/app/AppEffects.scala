package org.xast.xide.ui.app

import java.nio.file.{Files, Path}

import scala.swing.{Dialog, Swing, Window}
import scala.util.control.NonFatal

import org.xast.xide.core.Workspace
import org.xast.xide.core.app.{AppEffect, AppEvent, Answer}
import org.xast.xide.core.config.XideConfigStore
import org.xast.xide.core.diagnostic.TextPosition
import org.xast.xide.core.editor.EditorError
import org.xast.xide.core.log.Log
import org.xast.xide.core.workspace.RecentWorkspacesStore
import org.xast.xide.plugin.EditorHost
import org.xast.xide.ui.check.Checks

final class AppEffects(
   sessions: EditorSessions,
   recentStore: RecentWorkspacesStore,
   configStore: XideConfigStore,
   checks: Checks,
   window: () => Option[Window],
   exit: () => Unit,
):

   def run(effect: AppEffect, dispatch: AppEvent => Unit): Unit = effect match
      case AppEffect.OpenSession(id, file) =>
         val onDisk = Files.exists(file)
         val host: EditorHost = new EditorHost:
            override def dirtyChanged(dirty: Boolean): Unit = dispatch(AppEvent.DirtyChanged(id, dirty))
            override def openFile(file: Path, at: Option[TextPosition]): Unit = dispatch(AppEvent.OpenFile(Workspace.normalize(file), at))

         sessions.open(id, file, host) match
            case Right(_)    => dispatch(AppEvent.SessionOpened(id, onDisk))
            case Left(error) => dispatch(AppEvent.SessionOpenFailed(id, error))

      case AppEffect.HandleIntent(id, intent) =>
         val result = sessions
            .get(id)
            .toRight(EditorError("the editor is closed"))
            .flatMap(_.handle(intent))

         dispatch(AppEvent.IntentFinished(id, intent, result))

      case AppEffect.Reveal(id, at) =>
         sessions.get(id).foreach(_.reveal(at))

      case AppEffect.DisposeSession(id) =>
         sessions.close(id)

      case AppEffect.AskUnsaved(tab, file) =>
         Swing.onEDT(dispatch(AppEvent.UnsavedAnswered(tab, ask(file))))

      case AppEffect.SaveRecent(recent) =>
         recentStore.save(recent)

      case AppEffect.WriteConfig(config) =>
         configStore.save(config)

      case AppEffect.LoadConfig =>
         dispatch(AppEvent.ConfigLoaded(configStore.load()))

      case AppEffect.Check(file, trigger) =>
         checks.run(file, trigger, dispatch)

      case AppEffect.ReportError(message) =>
         Log.error(message)

      case AppEffect.Exit =>
         exit()

   private def ask(file: Path): Answer =
      try
         Dialog.showOptions(
            parent      = window().orNull,
            message     = s"Do you want to save the changes to ${file.getFileName}?",
            title       = "Unsaved changes",
            optionType  = Dialog.Options.YesNoCancel,
            messageType = Dialog.Message.Warning,
            icon        = null,
            entries     = List("Save", "Don't save", "Cancel"),
            initial     = 0,
         ) match
            case Dialog.Result.Yes => Answer.Save
            case Dialog.Result.No  => Answer.Discard
            case _                 => Answer.Cancel
      catch
         case NonFatal(e) =>
            Log.error("Cannot ask about unsaved changes", e)
            Answer.Cancel
