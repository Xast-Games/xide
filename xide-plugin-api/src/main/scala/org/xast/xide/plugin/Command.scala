package org.xast.xide.plugin

import javax.swing.KeyStroke

enum MenuEntry:
   case Item(command: Command)
   case Separator
   case Submenu(title: String, entries: List[MenuEntry])

   def commands: List[Command] = this match
      case Item(command)       => List(command)
      case Separator           => Nil
      case Submenu(_, entries) => entries.flatMap(_.commands)

final case class Command(
   id: CommandId,
   title: String,
   keys: Option[KeyStroke] = None,
   scope: Scope = Scope.Global,
   enabled: XideHost => Boolean = _ => true,
   run: XideHost => Unit,
   checked: Option[XideHost => Boolean] = None,
)

final case class CommandId(value: String)

enum Scope:
   case Global
   case Editor
