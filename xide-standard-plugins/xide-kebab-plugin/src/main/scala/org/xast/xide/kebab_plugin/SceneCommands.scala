package org.xast.xide.kebab_plugin

import java.awt.event.KeyEvent.*
import javax.swing.KeyStroke

import org.xast.kebab.embed.KebabSession
import org.xast.xide.plugin.{Command, CommandId, Keys, MenuEntry, Scope, XideHost}

object SceneCommands:

   val menu: List[MenuEntry] = List(
      item("kebab.duplicate", "Duplicate", Keys.ctrl(VK_D), _.duplicate()),
      item("kebab.editObject", "Edit selected object...", Keys.ctrl(VK_E), _.editSelected()),
      item("kebab.openPrefab", "Open prefab", Keys.ctrlAlt(VK_O), _.openPrefab()),
      MenuEntry.Separator,
      item("kebab.placementRay", "Placement ray", Keys.ctrlShift(VK_P), _.togglePlacementRay()),
      item("kebab.snapToGrid", "Snap to grid", Keys.ctrlShift(VK_G), _.toggleSnapping()),
   )

   private def item(id: String, title: String, keys: KeyStroke, action: KebabSession => Unit): MenuEntry =
      MenuEntry.Item(Command(
         id      = CommandId(id),
         title   = title,
         keys    = Some(keys),
         scope   = Scope.Editor,
         enabled = scene(_).isDefined,
         run     = scene(_).foreach(action),
      ))

   private def scene(host: XideHost): Option[KebabSession] =
      host.activeEditor.map(_.session).collect { case session: SceneSession => session }.flatMap(_.loaded)
