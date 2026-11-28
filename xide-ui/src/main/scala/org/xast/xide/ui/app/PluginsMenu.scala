package org.xast.xide.ui.app

import scala.swing.Menu

import org.xast.xide.plugin.{Contribution, XidePlugin}
import org.xast.xide.ui.keymap.Keymap

object PluginsMenu:

   def build(plugins: List[XidePlugin], keymap: Keymap): Menu =
      val menu = CommandMenus.menu("Plugins")

      val withMenus = plugins.flatMap: plugin =>
         val entries = plugin.contributions.collect { case Contribution.Menu(entries) => entries }.flatten
         Option.when(entries.nonEmpty)(plugin -> entries)

      withMenus.foreach: (plugin, entries) =>
         menu.contents += CommandMenus.fill(CommandMenus.menu(plugin.name), entries, keymap)

      if withMenus.isEmpty then
         menu.contents += CommandMenus.disabledItem("No plugin commands")

      menu
