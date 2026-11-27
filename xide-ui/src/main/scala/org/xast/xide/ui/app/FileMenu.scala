package org.xast.xide.ui.app

import javax.swing.JMenu

import org.xast.xide.core.app.AppEvent
import org.xast.xide.core.utils.discard
import org.xast.xide.core.workspace.RecentWorkspaces
import org.xast.xide.ui.keymap.Keymap

final class FileMenu(commands: AppCommands, keymap: Keymap, dispatch: AppEvent => Unit):

   private val recentMenu: JMenu = CommandMenus.menu("Open recent")

   val menu: JMenu = CommandMenus.menu("File")

   discard(menu.add(CommandMenus.item(keymap.bound(commands.newFile))))
   menu.addSeparator()
   discard(menu.add(CommandMenus.item(keymap.bound(commands.openFile))))
   discard(menu.add(CommandMenus.item(keymap.bound(commands.openFolder))))
   discard(menu.add(recentMenu))
   menu.addSeparator()
   discard(menu.add(CommandMenus.item(keymap.bound(commands.save))))
   discard(menu.add(CommandMenus.item(keymap.bound(commands.saveAll))))
   menu.addSeparator()
   discard(menu.add(CommandMenus.item(keymap.bound(commands.exit))))

   def showRecent(recent: RecentWorkspaces): Unit =
      recentMenu.removeAll()

      val workspaces = recent.items.flatMap(ws => ws.path.map(ws -> _))

      workspaces.zipWithIndex.foreach { case ((workspace, path), index) =>
         val item =
            if index == 0 then CommandMenus.plainItem(path.toString)(Keymap.run(commands.openLatest))
            else CommandMenus.plainItem(path.toString)(commands.open(workspace))

         if index == 0 then
            keymap.bound(commands.openLatest).keys.foreach(CommandMenus.showKeys(item, _))

         discard(recentMenu.add(item))
      }

      if workspaces.isEmpty then
         val empty = CommandMenus.plainItem("No recent workspaces")(())
         empty.setEnabled(false)
         discard(recentMenu.add(empty))
      else
         recentMenu.addSeparator()
         discard(recentMenu.add(CommandMenus.plainItem("Clear recent workspaces")(dispatch(AppEvent.RecentCleared))))
