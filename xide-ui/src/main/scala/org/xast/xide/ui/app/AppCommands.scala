package org.xast.xide.ui.app

import java.io.File
import java.nio.file.Files
import javax.swing.JFrame

import org.xast.xide.core.Workspace
import org.xast.xide.core.app.{AppEvent, AppModel}
import org.xast.xide.core.editor.Intent
import org.xast.xide.plugin.{Command, CommandId, MenuEntry, Scope}
import org.xast.xide.ui.keymap.Keys
import org.xast.xide.ui.utils.FileChooser
import org.xast.xide.ui.utils.FileChooser.FileChooserMode

final class AppCommands(
   dispatch: AppEvent => Unit,
   model: () => AppModel,
   frame: () => Option[JFrame],
):

   val newFile: Command = command("xide.newFile", "New file...", "control N"):
      choose(FileChooserMode.FILES, save = true)(fileChosen)

   val openFile: Command = command("xide.openFile", "Open file...", "control O"):
      choose(FileChooserMode.FILES, save = false)(fileChosen)

   val openFolder: Command = command("xide.openFolder", "Open folder...", "control shift O"):
      choose(FileChooserMode.DIRS, save = false)(folderChosen)

   val openLatest: Command = command(
      "xide.openLatest", "Open the latest workspace", "control shift R",
      enabled = () => model().recent.items.nonEmpty,
   )(model().recent.items.headOption.foreach(open))

   val save: Command = command("xide.save", "Save", "control S", enabled = hasTab):
      dispatch(AppEvent.IntentRequested(Intent.Save))

   val saveAll: Command = command(
      "xide.saveAll", "Save all", "control shift S",
      enabled = () => model().tabs.exists(_.dirty),
   )(dispatch(AppEvent.SaveAll))

   val exit: Command = command("xide.exit", "Exit", "control Q"):
      dispatch(AppEvent.QuitRequested)

   val undo: Command = intent("xide.undo", "Undo", "control Z", Intent.Undo)
   val redo: Command = intent("xide.redo", "Redo", "control Y", Intent.Redo)
   val cut: Command = intent("xide.cut", "Cut", "control X", Intent.Cut)
   val copy: Command = intent("xide.copy", "Copy", "control C", Intent.Copy)
   val paste: Command = intent("xide.paste", "Paste", "control V", Intent.Paste)
   val delete: Command = intent("xide.delete", "Delete", "DELETE", Intent.Delete)
   val selectAll: Command = intent("xide.selectAll", "Select all", "control A", Intent.SelectAll)

   val all: List[Command] = List(
      newFile, openFile, openFolder, openLatest, save, saveAll, exit,
      undo, redo, cut, copy, paste, delete, selectAll,
   )

   val editMenu: List[MenuEntry] = List(
      MenuEntry.Item(undo),
      MenuEntry.Item(redo),
      MenuEntry.Separator,
      MenuEntry.Item(cut),
      MenuEntry.Item(copy),
      MenuEntry.Item(paste),
      MenuEntry.Item(delete),
      MenuEntry.Separator,
      MenuEntry.Item(selectAll),
   )

   def open(workspace: Workspace): Unit = workspace match
      case Workspace.Directory(dir)     => dispatch(AppEvent.FolderChosen(dir))
      case Workspace.ExistingFile(file) => dispatch(AppEvent.OpenFile(file))

      case Workspace.Blank | Workspace.NewFile(_) | Workspace.Combined(_) => ()

   private def hasTab: () => Boolean =
      () => model().activeTab.isDefined

   private def intent(id: String, title: String, keys: String, intent: Intent): Command =
      command(id, title, keys, Scope.Editor, hasTab)(dispatch(AppEvent.IntentRequested(intent)))

   private def command(
      id: String,
      title: String,
      keys: String,
      scope: Scope = Scope.Global,
      enabled: () => Boolean = () => true,
   )(action: => Unit): Command =
      Command(
         id      = CommandId(id),
         title   = title,
         keys    = Keys.parse(keys),
         scope   = scope,
         enabled = enabled,
         run     = () => action,
      )

   private def fileChosen(file: File): AppEvent =
      val path = Workspace.normalize(file.toPath)
      AppEvent.FileChosen(path, Files.exists(path))

   private def folderChosen(dir: File): AppEvent =
      AppEvent.FolderChosen(Workspace.normalize(dir.toPath))

   private def choose(mode: FileChooserMode, save: Boolean)(toEvent: File => AppEvent): Unit =
      val chooser = new FileChooser(mode)
      val owner = frame().orNull

      if save then
         chooser.save(owner, file => dispatch(toEvent(file)))
      else
         chooser.open(owner, file => dispatch(toEvent(file)))
