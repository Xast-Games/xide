package org.xast.xide.ui.keymap

import java.awt.{Component, KeyEventDispatcher, KeyboardFocusManager, Window}
import java.awt.event.KeyEvent
import javax.swing.{JComponent, KeyStroke, SwingUtilities}
import javax.swing.text.JTextComponent

import org.xast.xide.plugin.{Command, Keys, XideHost}

final class KeymapDispatcher(
   window: () => Option[Window],
   keymap: () => Keymap,
   editor: () => List[Component],
   host: XideHost,
) extends KeyEventDispatcher:

   private var swallowTyped: Boolean = false

   override def dispatchKeyEvent(event: KeyEvent): Boolean = event.getID match
      case KeyEvent.KEY_PRESSED =>
         swallowTyped = false

         command(event) match
            case Some(command) =>
               swallowTyped = true
               event.consume()
               SwingUtilities.invokeLater(() => Keymap.run(command, host))
               true

            case None =>
               false

      case KeyEvent.KEY_TYPED if swallowTyped =>
         swallowTyped = false
         event.consume()
         true

      case _ =>
         false

   private def command(event: KeyEvent): Option[Command] =
      val source = event.getComponent

      if source == null || !window().exists(w => source == w || SwingUtilities.getWindowAncestor(source) == w) then
         None
      else
         val stroke = Keys.of(event)
         val owner = Option(KeyboardFocusManager.getCurrentKeyboardFocusManager.getFocusOwner).getOrElse(source)

         val focus = Focus(
            textField = TextFields.wants(owner, stroke),
            inEditor  = editor().exists(within(owner, _)),
         )

         keymap().resolve(stroke, focus, host)

   private def within(owner: Component, ancestor: Component): Boolean =
      owner == ancestor || SwingUtilities.isDescendingFrom(owner, ancestor)

object TextFields:

   def wants(owner: Component, stroke: KeyStroke): Boolean = owner match
      case text: JTextComponent if text.isEnabled =>
         val typing = text.isEditable && !Keys.hasCommandModifier(stroke)
         typing || text.getInputMap(JComponent.WHEN_FOCUSED).get(stroke) != null

      case _ =>
         false
