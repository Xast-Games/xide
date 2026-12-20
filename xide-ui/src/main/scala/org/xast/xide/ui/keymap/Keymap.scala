package org.xast.xide.ui.keymap

import javax.swing.KeyStroke

import scala.util.control.NonFatal

import org.xast.xide.core.log.Log
import org.xast.xide.plugin.{Command, CommandId, Keys, Scope, XideHost}

final case class Keymap(
   commands: List[Command],
   taken: Map[KeyStroke, CommandId],
):

   def resolve(stroke: KeyStroke, focus: Focus, host: XideHost): Option[Command] =
      if focus.textField then
         None
      else
         val bound = commands.filter(_.keys.contains(stroke))
         val editor = bound.filter(command => command.scope == Scope.Editor && focus.inEditor)
         val global = bound.filter(_.scope == Scope.Global)

         (editor ++ global).find(Keymap.isEnabled(_, host))

   def bound(command: Command): Command =
      commands.find(_.id == command.id).getOrElse(command)

   def add(
      more: List[Command],
      overrides: Map[CommandId, Option[KeyStroke]],
   ): (Keymap, List[String]) =
      more.foldLeft((this, List.empty[String])) { case ((keymap, problems), command) =>
         keymap.addOne(command, overrides) match
            case (next, Some(problem)) => (next, problems :+ problem)
            case (next, None)          => (next, problems)
      }

   private def addOne(
      command: Command,
      overrides: Map[CommandId, Option[KeyStroke]],
   ): (Keymap, Option[String]) =
      val id = command.id.value

      if commands.exists(_.id == command.id) then
         (this, Some(s"Command `$id` is defined twice, the second one is skipped"))
      else
         overrides.getOrElse(command.id, command.keys) match
            case Some(stroke) if Keys.isBare(stroke) =>
               (
                  append(command.copy(keys = None)),
                  Some(s"Command `$id`: ${Keys.show(stroke)} needs Ctrl, Alt or Meta, keys like it belong to the focused component"),
               )

            case Some(stroke) if taken.contains(stroke) =>
               (
                  append(command.copy(keys = None)),
                  Some(s"Command `$id`: ${Keys.show(stroke)} is already used by `${taken(stroke).value}`"),
               )

            case Some(stroke) =>
               (append(command.copy(keys = Some(stroke))).copy(taken = taken + (stroke -> command.id)), None)

            case None =>
               (append(command.copy(keys = None)), None)

   private def append(command: Command): Keymap =
      copy(commands = commands :+ command)

object Keymap:

   val empty: Keymap = Keymap(Nil, Map.empty)

   def isEnabled(command: Command, host: XideHost): Boolean =
      try
         command.enabled(host)
      catch
         case NonFatal(e) =>
            Log.error(s"Command `${command.id.value}` cannot tell if it is enabled", e)
            false

   def checked(command: Command, host: XideHost): Boolean =
      try
         command.checked.exists(_(host))
      catch
         case NonFatal(e) =>
            Log.error(s"Command `${command.id.value}` cannot tell if it is checked", e)
            false

   def run(command: Command, host: XideHost): Unit =
      try
         command.run(host)
      catch
         case NonFatal(e) => Log.error(s"Command `${command.id.value}` failed", e)

final case class Focus(
   textField: Boolean,
   inEditor: Boolean,
)
