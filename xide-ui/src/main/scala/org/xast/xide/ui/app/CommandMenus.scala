package org.xast.xide.ui.app

import javax.swing.{JComponent, JMenu, JMenuItem, KeyStroke}
import javax.swing.event.{MenuEvent, MenuListener}

import org.xast.xide.core.utils.discard
import org.xast.xide.plugin.{Command, MenuEntry}
import org.xast.xide.ui.keymap.Keymap
import org.xast.xide.ui.utils.XideStyle

object CommandMenus:

   private val commandProperty: String = "xide.command"

   def menu(title: String): JMenu =
      val menu = new JMenu(title)
      menu.setFont(XideStyle.getCurrent().uiFont)

      menu.addMenuListener(new MenuListener:
         override def menuSelected(e: MenuEvent): Unit = refresh(menu)
         override def menuDeselected(e: MenuEvent): Unit = ()
         override def menuCanceled(e: MenuEvent): Unit = ()
      )

      menu

   def item(command: Command): JMenuItem =
      val item = plainItem(command.title)(Keymap.run(command))
      command.keys.foreach(showKeys(item, _))
      item.putClientProperty(commandProperty, command)
      item

   def plainItem(title: String)(action: => Unit): JMenuItem =
      val item = new JMenuItem(title)
      item.setFont(XideStyle.getCurrent().uiFont)
      item.addActionListener(_ => action)
      item

   def showKeys(item: JMenuItem, stroke: KeyStroke): Unit =
      item.setAccelerator(stroke)
      item.getInputMap(JComponent.WHEN_IN_FOCUSED_WINDOW).put(stroke, "none")

   def fill(menu: JMenu, entries: List[MenuEntry], keymap: Keymap): JMenu =
      entries.foreach:
         case MenuEntry.Item(command) =>
            discard(menu.add(item(keymap.bound(command))))

         case MenuEntry.Separator =>
            menu.addSeparator()

         case MenuEntry.Submenu(title, children) =>
            discard(menu.add(fill(this.menu(title), children, keymap)))

      menu

   private def refresh(menu: JMenu): Unit =
      menu.getMenuComponents.foreach:
         case item: JMenuItem =>
            item.getClientProperty(commandProperty) match
               case command: Command => item.setEnabled(Keymap.isEnabled(command))
               case _                => ()

         case _ => ()
