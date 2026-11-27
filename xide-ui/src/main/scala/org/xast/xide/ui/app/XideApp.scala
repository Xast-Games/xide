package org.xast.xide.ui.app

import javax.swing.{JComponent, JFrame}

import org.xast.xide.core.Workspace
import org.xast.xide.core.app.{AppEffect, AppLogic, AppModel, AppEvent, Runtime}
import org.xast.xide.core.event.{EventBus, FileOpenRequestedEvent, WorkspaceChangedEvent}
import org.xast.xide.core.utils.XideDirs
import org.xast.xide.core.workspace.RecentWorkspacesStore
import org.xast.xide.plugin.{Contribution, XidePlugin}
import org.xast.xide.ui.components.menu.MenuItem
import org.xast.xide.ui.editor.TextEditorProvider

trait AppShell:
   def attach(frame: JFrame): Unit
   def editorArea: JComponent
   def fileMenu: Array[MenuItem]
   def workspace: Workspace
   def quit(): Unit

final class XideApp(
   initialWorkspace: Workspace,
   plugins: List[XidePlugin],
   eventBus: EventBus,
) extends AppShell:

   private var frame: Option[JFrame] = None

   private val recentStore = RecentWorkspacesStore(
      XideDirs.config.resolve(RecentWorkspacesStore.fileName)
   )

   private val sessions = EditorSessions(
      plugins.flatMap(_.contributions).collect { case Contribution.FileType(provider) => provider },
      TextEditorProvider,
   )

   private val tabs = EditorTabs(sessions, dispatch)
   private val menu = FileMenu(dispatch, () => frame)
   private val effects = AppEffects(sessions, recentStore, () => frame, () => System.exit(0))

   private val runtime = Runtime[AppModel, AppEvent, AppEffect](
      initial      = AppLogic.init(initialWorkspace, recentStore.load()),
      update       = AppLogic.update,
      render       = render,
      runEffect    = effects.run,
      effectFailed = AppLogic.effectFailed,
   )

   menu.showRecent(runtime.model.recent)

   eventBus.subscribe(
      classOf[FileOpenRequestedEvent],
      e => if !e.file.isDirectory then dispatch(AppEvent.OpenFile(Workspace.normalize(e.file.toPath))),
   )

   def start(): Unit =
      runtime.start()

   def dispatch(msg: AppEvent): Unit =
      runtime.dispatch(msg)

   private def render(prev: AppModel, next: AppModel): Unit =
      tabs.render(prev, next)

      if prev.recent != next.recent then
         menu.showRecent(next.recent)

      if prev.workspace != next.workspace then
         eventBus.publish(new WorkspaceChangedEvent(next.workspace))

   override def attach(frame: JFrame): Unit =
      this.frame = Some(frame)

   override def editorArea: JComponent = tabs.peer

   override def fileMenu: Array[MenuItem] = menu.items

   override def workspace: Workspace = runtime.model.workspace

   override def quit(): Unit = dispatch(AppEvent.QuitRequested)
