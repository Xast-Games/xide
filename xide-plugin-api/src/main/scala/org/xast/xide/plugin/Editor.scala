package org.xast.xide.plugin

import java.nio.file.Path

import scala.swing.Component

import org.xast.xide.core.diagnostic.{Diagnostic, TextPosition}
import org.xast.xide.core.editor.{EditorError, Intent}

trait EditorProvider:
   def claim(file: Path): Claim
   def open(file: Path, host: EditorHost): Either[EditorError, EditorSession]

trait EditorSession extends AutoCloseable:
   def component: Component
   def panels: List[Component] = Nil
   def dirty: Boolean
   def handle(intent: Intent): Either[EditorError, Unit]
   def showDiagnostics(source: String, found: Vector[Diagnostic]): Unit = ()
   def reveal(at: TextPosition): Unit = ()

trait EditorHost:
   def dirtyChanged(dirty: Boolean): Unit
   def openFile(file: Path, at: Option[TextPosition] = None): Unit

enum Claim:
   case No
   case Preview
   case Edit
