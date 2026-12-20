package org.xast.xide.ui.app

import java.nio.file.Path

import scala.swing.Menu

import org.xast.xide.core.Workspace
import org.xast.xide.core.app.AppEvent
import org.xast.xide.core.workspace.RecentWorkspaces
import org.xast.xide.plugin.XideHost
import org.xast.xide.ui.keymap.Keymap

final class FileMenu(commands: AppCommands, keymap: Keymap, host: XideHost, dispatch: AppEvent => Unit):

   private val recentMenu: Menu = CommandMenus.menu("Open recent")

   val menu: Menu = CommandMenus.menu("File")

   menu.contents += CommandMenus.item(keymap.bound(commands.newFile), host)
   menu.peer.addSeparator()
   menu.contents += CommandMenus.item(keymap.bound(commands.openFile), host)
   menu.contents += CommandMenus.item(keymap.bound(commands.openFolder), host)
   menu.contents += recentMenu
   menu.peer.addSeparator()
   menu.contents += CommandMenus.item(keymap.bound(commands.save), host)
   menu.contents += CommandMenus.item(keymap.bound(commands.saveAll), host)
   menu.peer.addSeparator()
   menu.contents += CommandMenus.item(keymap.bound(commands.exit), host)

   def showRecent(recent: RecentWorkspaces): Unit =
      recentMenu.contents.clear()

      val workspaces = recent.items.flatMap(ws => ws.path.map(ws -> _))
      val latest = recent.latestFolder
      val (folders, files) = workspaces.partition:
         case (Workspace.Directory(_), _) => true
         case _                           => false

      def add(workspace: Workspace, path: Path): Unit =
         val item =
            if latest.contains(workspace) then CommandMenus.plainItem(path.toString)(Keymap.run(commands.openLatest, host))
            else CommandMenus.plainItem(path.toString)(commands.open(workspace))

         if latest.contains(workspace) then
            keymap.bound(commands.openLatest).keys.foreach(CommandMenus.showKeys(item, _))

         recentMenu.contents += item

      folders.foreach(add)
      if folders.nonEmpty && files.nonEmpty then recentMenu.peer.addSeparator()
      files.foreach(add)

      if workspaces.isEmpty then
         recentMenu.contents += CommandMenus.disabledItem("No recent workspaces")
      else
         recentMenu.peer.addSeparator()
         recentMenu.contents += CommandMenus.plainItem("Clear recent workspaces")(dispatch(AppEvent.RecentCleared))
