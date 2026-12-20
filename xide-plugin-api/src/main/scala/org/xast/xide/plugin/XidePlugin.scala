package org.xast.xide.plugin

import org.xast.xide.core.config.SettingsGroup

trait XidePlugin:
   def id: PluginId
   def name: String
   def contributions: List[Contribution]

final case class PluginId(value: String)

enum Contribution:
   case FileType(provider: EditorProvider)
   case Language(support: LanguageSupport)
   case Menu(entries: List[MenuEntry])
   case Tool(tool: SideBarTool)
   case BottomPanel(tab: BottomTab)
   case Settings(group: SettingsGroup)