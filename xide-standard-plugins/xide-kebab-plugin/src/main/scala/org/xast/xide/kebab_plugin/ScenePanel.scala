package org.xast.xide.kebab_plugin

import javax.swing.JComponent

import scala.swing.{AbstractButton, Action, Component, MenuItem, PopupMenu}
import scala.swing.event.ButtonClicked

import org.xast.xide.core.utils.{LucideIcon, discard}
import org.xast.xide.plugin.{ActiveEditor, MenuEntry, XideHost}
import org.xast.xide.ui.components.{PanelStyle, ToolPanel}

final class ScenePanel(host: XideHost, title: String, part: SceneSession => Component, buttons: AbstractButton*) extends ToolPanel(title):

   private val empty = PanelStyle.placeholder("Open a scene to see its objects")

   actions(buttons*)
   show(host.activeEditor)
   discard(host.onActiveEditorChanged(show))

   private def show(active: Option[ActiveEditor]): Unit =
      val scene = active.collect { case ActiveEditor(file, session: SceneSession) => (file, session) }

      subtitle = scene.fold("")(_._1.getFileName.toString)
      buttons.foreach(_.enabled = scene.isDefined)
      content = scene.fold(empty): (_, session) =>
         val shown = part(session)
         PanelStyle.adopt(shown.peer)
         shown

object ScenePanel:

   def outliner(host: XideHost): ScenePanel =
      val add = PanelStyle.button(LucideIcon.Plus, "Add object")
      val frame = PanelStyle.button(LucideIcon.Focus, "Frame selected  (F)")

      add.reactions += { case ButtonClicked(_) => menu(host, SceneCommands.additions).show(add, 0, add.size.height) }
      frame.reactions += { case ButtonClicked(_) => scene(host).foreach(_.frameSelected()) }

      ScenePanel(host, "Outliner", _.outliner, add, frame)

   def inspector(host: XideHost): ScenePanel =
      ScenePanel(host, "Inspector", _.inspector)

   private def menu(host: XideHost, entries: List[MenuEntry]): PopupMenu =
      new PopupMenu:
         entries.foreach:
            case MenuEntry.Item(command) =>
               contents += new MenuItem(Action(command.title)(command.run(host))):
                  enabled = command.enabled(host)
                  command.keys.foreach: keys =>
                     peer.setAccelerator(keys)
                     peer.getInputMap(JComponent.WHEN_IN_FOCUSED_WINDOW).put(keys, "none")

            case MenuEntry.Separator =>
               peer.addSeparator()

            case MenuEntry.Submenu(_, _) =>
               ()

   private def scene(host: XideHost) =
      host.activeEditor.map(_.session).collect { case session: SceneSession => session }.flatMap(_.loaded)
