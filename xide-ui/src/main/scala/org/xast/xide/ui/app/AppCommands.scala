package org.xast.xide.ui.app

import java.awt.event.KeyEvent.*
import java.io.File
import java.nio.file.Files

import scala.swing.{FileChooser, Window}

import org.xast.xide.core.Workspace
import org.xast.xide.core.app.{AppEvent, AppModel}
import org.xast.xide.core.editor.Intent
import org.xast.xide.plugin.{Command, CommandId, Keys, MenuEntry, Scope, XideHost}

final class AppCommands(
   dispatch: AppEvent => Unit,
   model: () => AppModel,
   window: () => Option[Window],
):

   val newFile: Command = Command(
      id    = CommandId("xide.newFile"),
      title = "New file...",
      keys  = Some(Keys.ctrl(VK_N)),
      run   = _ => choose(FileChooser.SelectionMode.FilesOnly, save = true)(fileChosen),
   )

   val openFile: Command = Command(
      id    = CommandId("xide.openFile"),
      title = "Open file...",
      keys  = Some(Keys.ctrl(VK_O)),
      run   = _ => choose(FileChooser.SelectionMode.FilesOnly, save = false)(fileChosen),
   )

   val openFolder: Command = Command(
      id    = CommandId("xide.openFolder"),
      title = "Open folder...",
      keys  = Some(Keys.ctrlShift(VK_O)),
      run   = _ => choose(FileChooser.SelectionMode.DirectoriesOnly, save = false)(folderChosen),
   )

   val openLatest: Command = Command(
      id      = CommandId("xide.openLatest"),
      title   = "Open the latest folder",
      keys    = Some(Keys.ctrlShift(VK_R)),
      enabled = _ => model().recent.latestFolder.nonEmpty,
      run     = _ => model().recent.latestFolder.foreach(open),
   )

   val save: Command = Command(
      id      = CommandId("xide.save"),
      title   = "Save",
      keys    = Some(Keys.ctrl(VK_S)),
      enabled = hasTab,
      run     = _ => dispatch(AppEvent.IntentRequested(Intent.Save)),
   )

   val saveAll: Command = Command(
      id      = CommandId("xide.saveAll"),
      title   = "Save all",
      keys    = Some(Keys.ctrlShift(VK_S)),
      enabled = _ => model().tabs.exists(_.dirty),
      run     = _ => dispatch(AppEvent.SaveAll),
   )

   val exit: Command = Command(
      id    = CommandId("xide.exit"),
      title = "Exit",
      keys  = Some(Keys.ctrl(VK_Q)),
      run   = _ => dispatch(AppEvent.QuitRequested),
   )

   val undo: Command = Command(
      id      = CommandId("xide.undo"),
      title   = "Undo",
      keys    = Some(Keys.ctrl(VK_Z)),
      scope   = Scope.Editor,
      enabled = hasTab,
      run     = _ => dispatch(AppEvent.IntentRequested(Intent.Undo)),
   )

   val redo: Command = Command(
      id      = CommandId("xide.redo"),
      title   = "Redo",
      keys    = Some(Keys.ctrl(VK_Y)),
      scope   = Scope.Editor,
      enabled = hasTab,
      run     = _ => dispatch(AppEvent.IntentRequested(Intent.Redo)),
   )

   val cut: Command = Command(
      id      = CommandId("xide.cut"),
      title   = "Cut",
      keys    = Some(Keys.ctrl(VK_X)),
      scope   = Scope.Editor,
      enabled = hasTab,
      run     = _ => dispatch(AppEvent.IntentRequested(Intent.Cut)),
   )

   val copy: Command = Command(
      id      = CommandId("xide.copy"),
      title   = "Copy",
      keys    = Some(Keys.ctrl(VK_C)),
      scope   = Scope.Editor,
      enabled = hasTab,
      run     = _ => dispatch(AppEvent.IntentRequested(Intent.Copy)),
   )

   val paste: Command = Command(
      id      = CommandId("xide.paste"),
      title   = "Paste",
      keys    = Some(Keys.ctrl(VK_V)),
      scope   = Scope.Editor,
      enabled = hasTab,
      run     = _ => dispatch(AppEvent.IntentRequested(Intent.Paste)),
   )

   val delete: Command = Command(
      id      = CommandId("xide.delete"),
      title   = "Delete",
      keys    = Some(Keys.plain(VK_DELETE)),
      scope   = Scope.Editor,
      enabled = hasTab,
      run     = _ => dispatch(AppEvent.IntentRequested(Intent.Delete)),
   )

   val selectAll: Command = Command(
      id      = CommandId("xide.selectAll"),
      title   = "Select all",
      keys    = Some(Keys.ctrl(VK_A)),
      scope   = Scope.Editor,
      enabled = hasTab,
      run     = _ => dispatch(AppEvent.IntentRequested(Intent.SelectAll)),
   )

   val goToDefinition: Command = Command(
      id      = CommandId("xide.goToDefinition"),
      title   = "Go to definition",
      keys    = Some(Keys.plain(VK_F12)),
      scope   = Scope.Editor,
      enabled = hasTab,
      run     = _ => dispatch(AppEvent.IntentRequested(Intent.GoToDefinition)),
   )

   val complete: Command = Command(
      id      = CommandId("xide.complete"),
      title   = "Complete",
      keys    = Some(Keys.ctrl(VK_SPACE)),
      scope   = Scope.Editor,
      enabled = hasTab,
      run     = _ => dispatch(AppEvent.IntentRequested(Intent.Complete)),
   )

   val toggleBottomPanel: Command = Command(
      id      = CommandId("xide.toggleBottomPanel"),
      title   = "Bottom panel",
      keys    = Some(Keys.ctrl(VK_J)),
      checked = Some(_ => model().bottomPanel),
      run     = _ => dispatch(AppEvent.BottomPanelShown(!model().bottomPanel)),
   )

   val all: List[Command] = List(
      newFile, openFile, openFolder, openLatest, save, saveAll, exit, toggleBottomPanel,
      undo, redo, cut, copy, paste, delete, selectAll, goToDefinition, complete,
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
      MenuEntry.Separator,
      MenuEntry.Item(goToDefinition),
      MenuEntry.Item(complete),
   )

   def open(workspace: Workspace): Unit = workspace match
      case Workspace.Directory(dir)     => dispatch(AppEvent.FolderChosen(dir))
      case Workspace.ExistingFile(file) => dispatch(AppEvent.OpenFile(file))

      case Workspace.Blank | Workspace.NewFile(_) | Workspace.Combined(_) => ()

   private def hasTab: XideHost => Boolean =
      _ => model().activeTab.isDefined

   private def fileChosen(file: File): AppEvent =
      val path = Workspace.normalize(file.toPath)
      AppEvent.FileChosen(path, Files.exists(path))

   private def folderChosen(dir: File): AppEvent =
      AppEvent.FolderChosen(Workspace.normalize(dir.toPath))

   private def choose(mode: FileChooser.SelectionMode.Value, save: Boolean)(toEvent: File => AppEvent): Unit =
      val chooser = new FileChooser:
         fileSelectionMode = mode

      val owner = window().orNull
      val result = if save then chooser.showSaveDialog(owner) else chooser.showOpenDialog(owner)

      if result == FileChooser.Result.Approve then
         dispatch(toEvent(chooser.selectedFile))
