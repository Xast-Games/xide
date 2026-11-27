package org.xast.xide.ui.app

import java.io.File
import java.nio.file.Files
import java.util.Optional
import javax.swing.JFrame

import org.xast.xide.core.Workspace
import org.xast.xide.core.app.AppEvent
import org.xast.xide.core.workspace.RecentWorkspaces
import org.xast.xide.ui.components.menu.{Menu, MenuItem, SeparatorItem, SingleItem}
import org.xast.xide.ui.utils.FileChooser
import org.xast.xide.ui.utils.FileChooser.FileChooserMode

final class FileMenu(dispatch: AppEvent => Unit, frame: () => Option[JFrame]):

   private val recentMenu: Menu = new Menu("Open recent...", Array.empty[MenuItem])

   val items: Array[MenuItem] = Array(
      item("New file...", Some("control N"))(choose(FileChooserMode.FILES, save = true)(fileChosen)),
      new SeparatorItem(),
      item("Open file", Some("control O"))(choose(FileChooserMode.FILES, save = false)(fileChosen)),
      item("Open folder", Some("control shift O"))(choose(FileChooserMode.DIRS, save = false)(folderChosen)),
      recentMenu,
      new SeparatorItem(),
      item("Save", Some("control S"))(dispatch(AppEvent.Save)),
      item("Save all", Some("control shift S"))(dispatch(AppEvent.SaveAll)),
      new SeparatorItem(),
      item("Exit", Some("control Q"))(dispatch(AppEvent.QuitRequested)),
   )

   def showRecent(recent: RecentWorkspaces): Unit =
      val workspaces = recent.items.flatMap(ws => ws.path.map(ws -> _))

      val entries = workspaces.zipWithIndex.map { case ((ws, path), index) =>
         item(path.toString, Option.when(index == 0)("control shift R"))(open(ws))
      }

      val clear =
         if entries.isEmpty then Vector.empty
         else Vector(new SeparatorItem(), item("Clear recent workspaces...", None)(dispatch(AppEvent.RecentCleared)))

      recentMenu.setItems((entries ++ clear).toArray)

   private def open(workspace: Workspace): Unit = workspace match
      case Workspace.Directory(dir)     => dispatch(AppEvent.FolderChosen(dir))
      case Workspace.ExistingFile(file) => dispatch(AppEvent.OpenFile(file))

      case Workspace.Blank | Workspace.NewFile(_) | Workspace.Combined(_) => ()

   private def fileChosen(file: File): AppEvent =
      val path = Workspace.normalize(file.toPath)
      AppEvent.FileChosen(path, Files.exists(path))

   private def folderChosen(dir: File): AppEvent =
      AppEvent.FolderChosen(Workspace.normalize(dir.toPath))

   private def choose(mode: FileChooserMode, save: Boolean)(toMsg: File => AppEvent): Unit =
      val chooser = new FileChooser(mode)
      val owner = frame().orNull

      if save then
         chooser.save(owner, file => dispatch(toMsg(file)))
      else
         chooser.open(owner, file => dispatch(toMsg(file)))

   private def item(label: String, keys: Option[String])(action: => Unit): MenuItem =
      new SingleItem(label, Optional.ofNullable(keys.orNull), () => action)
