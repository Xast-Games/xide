package org.xast.xide.folder_tree_plugin

import org.xast.xide.core.config.{Setting, SettingKind, SettingsGroup}

object FolderTreeSettings:

   val hidden: Setting[List[String]] =
      Setting("explorer", "hidden", "Hidden files", "Names of files and folders the project tree does not show, one glob per line, e.g. *.class", List(".git"), SettingKind.Texts)

   val group: SettingsGroup = SettingsGroup("Project tree", List(hidden))
