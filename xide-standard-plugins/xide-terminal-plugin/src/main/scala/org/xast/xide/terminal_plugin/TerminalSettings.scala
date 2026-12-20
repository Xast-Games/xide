package org.xast.xide.terminal_plugin

import org.xast.xide.core.config.{Setting, SettingKind, SettingsGroup}

object TerminalSettings:

   val shell: Setting[List[String]] =
      Setting("terminal", "shell", "Shell", "The shell program and its arguments, one per line. Empty means bash on Linux and cmd.exe on Windows", Nil, SettingKind.Texts, restart = true)

   val group: SettingsGroup = SettingsGroup("Terminal", List(shell))
