package org.xast.xide.plugin

import java.nio.file.Path

import scala.swing.Component

import org.xast.xide.core.editor.EditorError

enum Claim:
   case No
   case Preview
   case Edit

enum Intent:
   case Save
   case Undo
   case Redo
   case Copy
   case Paste
   case Delete

trait EditorHost:
   def dirtyChanged(dirty: Boolean): Unit

trait EditorSession extends AutoCloseable:
   def component: Component
   def dirty: Boolean
   def handle(intent: Intent): Either[EditorError, Unit]

trait EditorProvider:
   def claim(file: Path): Claim
   def open(file: Path, host: EditorHost): Either[EditorError, EditorSession]
