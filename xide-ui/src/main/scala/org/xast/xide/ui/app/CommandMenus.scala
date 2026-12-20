package org.xast.xide.ui.app

import javax.swing.{JComponent, KeyStroke}
import javax.swing.event.{MenuEvent, MenuListener}

import scala.swing.{Action, CheckMenuItem, Component, Menu, MenuItem}

import org.xast.xide.plugin.{Command, MenuEntry, XideHost}
import org.xast.xide.ui.keymap.Keymap
import org.xast.xide.ui.utils.XideStyle

object CommandMenus:

   def menu(title: String): Menu =
      val menu = new Menu(title)
      menu.font = XideStyle.getCurrent().uiFont

      menu.peer.addMenuListener(new MenuListener:
         override def menuSelected(e: MenuEvent): Unit = refresh(menu)
         override def menuDeselected(e: MenuEvent): Unit = ()
         override def menuCanceled(e: MenuEvent): Unit = ()
      )

      menu

   def item(command: Command, host: XideHost): MenuItem =
      if command.checked.isDefined then CheckCommandItem(command, host) else CommandItem(command, host)

   def plainItem(title: String)(action: => Unit): MenuItem =
      val item = new MenuItem(Action(title)(action))
      item.font = XideStyle.getCurrent().uiFont
      item

   def disabledItem(title: String): MenuItem =
      val item = plainItem(title)(())
      item.enabled = false
      item

   def showKeys(item: MenuItem, stroke: KeyStroke): Unit =
      item.peer.setAccelerator(stroke)
      item.peer.getInputMap(JComponent.WHEN_IN_FOCUSED_WINDOW).put(stroke, "none")

   def fill(menu: Menu, entries: List[MenuEntry], keymap: Keymap, host: XideHost): Menu =
      entries.foreach:
         case MenuEntry.Item(command) =>
            menu.contents += item(keymap.bound(command), host)

         case MenuEntry.Separator =>
            menu.peer.addSeparator()

         case MenuEntry.Submenu(title, children) =>
            menu.contents += fill(this.menu(title), children, keymap, host)

      menu

   private def refresh(menu: Menu): Unit =
      menu.peer.getMenuComponents.collect { case item: JComponent => Component.wrap(item) }.foreach:
         case item: CommandItem =>
            item.enabled = Keymap.isEnabled(item.command, item.host)

         case item: CheckCommandItem =>
            item.enabled = Keymap.isEnabled(item.command, item.host)
            item.selected = item.enabled && Keymap.checked(item.command, item.host)

         case _ => ()

private final class CommandItem(val command: Command, val host: XideHost) extends MenuItem(Action(command.title)(Keymap.run(command, host))):

   font = XideStyle.getCurrent().uiFont
   command.keys.foreach(CommandMenus.showKeys(this, _))

private final class CheckCommandItem(val command: Command, val host: XideHost) extends CheckMenuItem(command.title):

   action = Action(command.title)(Keymap.run(command, host))
   font = XideStyle.getCurrent().uiFont
   command.keys.foreach(CommandMenus.showKeys(this, _))
