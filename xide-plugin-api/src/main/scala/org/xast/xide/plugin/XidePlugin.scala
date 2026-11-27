package org.xast.xide.plugin

final case class PluginId(value: String)

enum Contribution:
   case FileType(provider: EditorProvider)

trait XidePlugin:
   def id: PluginId
   def name: String
   def contributions: List[Contribution]
