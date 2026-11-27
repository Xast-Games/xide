package org.xast.xide.ui.app

import java.awt.Window
import java.nio.file.{Files, Path}
import javax.swing.{JOptionPane, SwingUtilities}

import scala.util.control.NonFatal

import org.xast.xide.core.app.{AppEffect, AppEvent, Answer}
import org.xast.xide.core.editor.EditorError
import org.xast.xide.core.log.Log
import org.xast.xide.core.workspace.RecentWorkspacesStore
import org.xast.xide.plugin.EditorHost

final class AppEffects(
   sessions: EditorSessions,
   recentStore: RecentWorkspacesStore,
   window: () => Option[Window],
   exit: () => Unit,
):

   def run(effect: AppEffect, dispatch: AppEvent => Unit): Unit = effect match
      case AppEffect.OpenSession(id, file) =>
         val onDisk = Files.exists(file)
         val host: EditorHost = dirty => dispatch(AppEvent.DirtyChanged(id, dirty))

         sessions.open(id, file, host) match
            case Right(_)    => dispatch(AppEvent.SessionOpened(id, onDisk))
            case Left(error) => dispatch(AppEvent.SessionOpenFailed(id, error))

      case AppEffect.HandleIntent(id, intent) =>
         val result = sessions
            .get(id)
            .toRight(EditorError("the editor is closed"))
            .flatMap(_.handle(intent))

         dispatch(AppEvent.IntentFinished(id, intent, result))

      case AppEffect.DisposeSession(id) =>
         sessions.close(id)

      case AppEffect.AskUnsaved(tab, file) =>
         SwingUtilities.invokeLater(() => dispatch(AppEvent.UnsavedAnswered(tab, ask(file))))

      case AppEffect.SaveRecent(recent) =>
         recentStore.save(recent)

      case AppEffect.ReportError(message) =>
         Log.error(message)

      case AppEffect.Exit =>
         exit()

   private def ask(file: Path): Answer =
      val options: Array[AnyRef] = Array("Save", "Don't save", "Cancel")

      try
         JOptionPane.showOptionDialog(
            window().orNull,
            s"Do you want to save the changes to ${file.getFileName}?",
            "Unsaved changes",
            JOptionPane.YES_NO_CANCEL_OPTION,
            JOptionPane.WARNING_MESSAGE,
            null,
            options,
            options(0),
         ) match
            case 0 => Answer.Save
            case 1 => Answer.Discard
            case _ => Answer.Cancel
      catch
         case NonFatal(e) =>
            Log.error("Cannot ask about unsaved changes", e)
            Answer.Cancel
