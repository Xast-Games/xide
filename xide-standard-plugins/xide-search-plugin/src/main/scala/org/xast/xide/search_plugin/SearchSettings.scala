package org.xast.xide.search_plugin

import org.xast.xide.core.config.{Setting, SettingKind, SettingsGroup}

object SearchSettings:

   final val section: String = "search"

   val ignoreFiles: Setting[Boolean] =
      Setting(section, "useIgnoreFiles", "Respect .gitignore", "Inside a git repository search only the files git does not ignore", true, SettingKind.Flag)

   val exclude: Setting[List[String]] =
      Setting(section, "exclude", "Always excluded", "Globs of files and folders that are never searched, one per line, e.g. *.lock", Nil, SettingKind.Texts)

   val maxResults: Setting[Long] =
      Setting(section, "maxResults", "Result limit", "The search stops after this many matches", 20000L, SettingKind.Number(100, 1000000))

   val group: SettingsGroup = SettingsGroup("Search", List(ignoreFiles, exclude, maxResults))
