package org.xast.xide.plugin

import java.nio.file.Path

import scala.swing.Window

import org.xast.xide.core.Workspace
import org.xast.xide.core.app.ToolId
import org.xast.xide.core.config.XideConfig
import org.xast.xide.core.diagnostic.{Problems, TextPosition}

trait XideHost:
   def window: Window
   def config: XideConfig
   def workspace: Workspace
   def onWorkspaceChanged(listener: Workspace => Unit): Subscription
   def activeEditor: Option[ActiveEditor]
   def openEditors: List[ActiveEditor]
   def onActiveEditorChanged(listener: Option[ActiveEditor] => Unit): Subscription
   def problems: Problems
   def onProblemsChanged(listener: Problems => Unit): Subscription
   def openFile(file: Path, at: Option[TextPosition] = None): Unit
   def showTool(id: ToolId): Unit

final case class ActiveEditor(file: Path, session: EditorSession)

trait Subscription extends AutoCloseable
