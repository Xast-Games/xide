package org.xast.xide.ui.app

import javax.swing.JMenu

import org.xast.xide.core.utils.discard
import org.xast.xide.plugin.{Contribution, XidePlugin}
import org.xast.xide.ui.keymap.Keymap

object PluginsMenu:

   def build(plugins: List[XidePlugin], keymap: Keymap): JMenu =
      val menu = CommandMenus.menu("Plugins")

      val withMenus = plugins.flatMap: plugin =>
         val entries = plugin.contributions.collect { case Contribution.Menu(entries) => entries }.flatten
         Option.when(entries.nonEmpty)(plugin -> entries)

      withMenus.foreach: (plugin, entries) =>
         discard(menu.add(CommandMenus.fill(CommandMenus.menu(plugin.name), entries, keymap)))

      if withMenus.isEmpty then
         val empty = CommandMenus.plainItem("No plugin commands")(())
         empty.setEnabled(false)
         discard(menu.add(empty))

      menu
