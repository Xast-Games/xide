package org.xast.xide.ui.editor

enum EditorAction:
   case TypeChar(ch: Char)
   case Backspace
   case Delete
   case Enter

   case MoveLeft(shift: Boolean)
   case MoveRight(shift: Boolean)
   case MoveUp(shift: Boolean)
   case MoveDown(shift: Boolean)
   case PressHome(shift: Boolean)
   case PressEnd(shift: Boolean)
   case MoveWordLeft(shift: Boolean)
   case MoveWordRight(shift: Boolean)
   case DocumentStart(shift: Boolean)
   case DocumentEnd(shift: Boolean)
   case DeleteWordLeft
   case DeleteWordRight
   case Indent
   case Outdent
   case ToggleComment
   case GoTo(line: Int, ch: Int)

   case SelectAll
   case Copy
   case Cut
   case RequestPaste
   case Paste(pastedText: String)
   case Replace(line: Int, from: Int, to: Int, text: String, imported: Option[(Int, String)] = None)
   case ReplaceAll(edits: Vector[(Position, Position, String)])
   case Undo
   case Redo

   case MousePressed(x: Int, y: Int, shift: Boolean, clicks: Int = 1)
   case MouseMoved(x: Int, y: Int)
   case MouseDragged(x: Int, y: Int)
   case MouseReleased(x: Int, y: Int)
   case MouseExited

   case Scroll(lines: Int)
   case BlinkCaret