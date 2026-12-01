package org.xast.xide.plugin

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