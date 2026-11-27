package org.xast.xide.plugin

import java.awt.Window
import java.nio.file.Path

import org.xast.xide.core.Workspace
import org.xast.xide.core.config.XideConfig

trait XideHost:
   def window: Window
   def config: XideConfig
   def workspace: Workspace
   def onWorkspaceChanged(listener: Workspace => Unit): Subscription
   def activeEditor: Option[ActiveEditor]
   def onActiveEditorChanged(listener: Option[ActiveEditor] => Unit): Subscription
   def openFile(file: Path): Unit

final case class ActiveEditor(file: Path, session: EditorSession)

trait Subscription extends AutoCloseable
