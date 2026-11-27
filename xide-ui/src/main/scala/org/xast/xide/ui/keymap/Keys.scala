package org.xast.xide.ui.keymap

import java.awt.event.InputEvent
import java.awt.event.KeyEvent
import java.awt.event.KeyEvent.*
import javax.swing.KeyStroke

object Keys:

   private val modifierMask: Int =
      InputEvent.SHIFT_DOWN_MASK | InputEvent.CTRL_DOWN_MASK | InputEvent.ALT_DOWN_MASK |
         InputEvent.META_DOWN_MASK | InputEvent.ALT_GRAPH_DOWN_MASK

   private val commandMask: Int =
      InputEvent.CTRL_DOWN_MASK | InputEvent.ALT_DOWN_MASK | InputEvent.META_DOWN_MASK |
         InputEvent.ALT_GRAPH_DOWN_MASK

   private val typingCodes: Set[Int] = Set(
      VK_SPACE, VK_ENTER, VK_TAB, VK_BACK_SPACE, VK_COMMA, VK_MINUS, VK_PERIOD, VK_SLASH,
      VK_SEMICOLON, VK_EQUALS, VK_OPEN_BRACKET, VK_BACK_SLASH, VK_CLOSE_BRACKET, VK_QUOTE,
      VK_BACK_QUOTE, VK_MULTIPLY, VK_ADD, VK_SUBTRACT, VK_DECIMAL, VK_DIVIDE, VK_SEPARATOR,
   )

   def parse(text: String): Option[KeyStroke] =
      Option(KeyStroke.getKeyStroke(text))

   def of(event: KeyEvent): KeyStroke =
      KeyStroke.getKeyStroke(event.getKeyCode, event.getModifiersEx & modifierMask)

   def hasCommandModifier(stroke: KeyStroke): Boolean =
      (stroke.getModifiers & commandMask) != 0

   def isBare(stroke: KeyStroke): Boolean =
      !hasCommandModifier(stroke) && isTyping(stroke.getKeyCode)

   def show(stroke: KeyStroke): String =
      val modifiers = InputEvent.getModifiersExText(stroke.getModifiers & modifierMask)
      val key = KeyEvent.getKeyText(stroke.getKeyCode)
      if modifiers.isEmpty then key else s"$modifiers+$key"

   private def isTyping(code: Int): Boolean =
      (code >= VK_0 && code <= VK_9) ||
         (code >= VK_A && code <= VK_Z) ||
         (code >= VK_NUMPAD0 && code <= VK_NUMPAD9) ||
         typingCodes.contains(code)
