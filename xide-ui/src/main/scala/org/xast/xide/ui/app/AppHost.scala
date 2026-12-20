package org.xast.xide.ui.app

import java.nio.file.Path

import scala.collection.mutable
import scala.swing.Window
import scala.util.control.NonFatal

import org.xast.xide.core.Workspace
import org.xast.xide.core.app.{AppEvent, AppModel, ToolId}
import org.xast.xide.core.config.{Setting, SettingsGroup, XideConfig}
import org.xast.xide.core.diagnostic.{Problems, TextPosition}
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.discard
import org.xast.xide.plugin.{ActiveEditor, Subscription, XideHost}

final class AppHost(
   frame: () => Window,
   override val configFile: Path,
   declared: () => List[SettingsGroup],
   model: () => AppModel,
   sessions: EditorSessions,
   dispatch: AppEvent => Unit,
) extends XideHost:

   private val workspaceListeners = mutable.ListBuffer.empty[Workspace => Unit]
   private val editorListeners = mutable.ListBuffer.empty[Option[ActiveEditor] => Unit]
   private val problemListeners = mutable.ListBuffer.empty[Problems => Unit]
   private val configListeners = mutable.ListBuffer.empty[XideConfig => Unit]

   override def window: Window = frame()

   override def config: XideConfig = model().config

   override def onConfigChanged(listener: XideConfig => Unit): Subscription =
      subscribe(configListeners, listener)

   override def settings: List[SettingsGroup] = declared()

   override def change[A](setting: Setting[A], value: Option[A]): Unit =
      dispatch(AppEvent.SettingChanged(setting.section, setting.key, value.map(setting.field)))

   override def workspace: Workspace = model().workspace

   override def onWorkspaceChanged(listener: Workspace => Unit): Subscription =
      subscribe(workspaceListeners, listener)

   override def activeEditor: Option[ActiveEditor] = activeIn(model())

   override def openEditors: List[ActiveEditor] =
      model().tabs.toList.flatMap(tab => sessions.get(tab.id).map(ActiveEditor(tab.file, _)))

   override def onActiveEditorChanged(listener: Option[ActiveEditor] => Unit): Subscription =
      subscribe(editorListeners, listener)

   override def problems: Problems = model().problems

   override def onProblemsChanged(listener: Problems => Unit): Subscription =
      subscribe(problemListeners, listener)

   override def openFile(file: Path, at: Option[TextPosition]): Unit =
      dispatch(AppEvent.OpenFile(Workspace.normalize(file), at))

   override def showTool(id: ToolId): Unit =
      dispatch(AppEvent.ToolShown(id))

   def render(prev: AppModel, next: AppModel): Unit =
      if prev.workspace != next.workspace then
         notify(workspaceListeners, next.workspace)

      if prev.active != next.active then
         notify(editorListeners, activeIn(next))

      if prev.problems != next.problems then
         notify(problemListeners, next.problems)

      if prev.config != next.config then
         notify(configListeners, next.config)

   private def activeIn(model: AppModel): Option[ActiveEditor] =
      model.activeTab.flatMap(tab => sessions.get(tab.id).map(ActiveEditor(tab.file, _)))

   private def subscribe[A](listeners: mutable.ListBuffer[A => Unit], listener: A => Unit): Subscription =
      listeners += listener
      () => discard(listeners -= listener)

   private def notify[A](listeners: mutable.ListBuffer[A => Unit], value: A): Unit =
      listeners.toList.foreach: listener =>
         try
            listener(value)
         catch
            case NonFatal(e) => Log.error("A plugin failed to handle a change", e)
