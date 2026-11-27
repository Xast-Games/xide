package org.xast.xide.ui.app

import java.awt.{Component, KeyboardFocusManager}
import javax.swing.{JComponent, JFrame, JMenu}

import org.xast.xide.core.Workspace
import org.xast.xide.core.app.{AppEffect, AppEvent, AppLogic, AppModel, Runtime}
import org.xast.xide.core.config.XideConfig
import org.xast.xide.core.event.{EventBus, FileOpenRequestedEvent, WorkspaceChangedEvent}
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.XideDirs
import org.xast.xide.core.workspace.RecentWorkspacesStore
import org.xast.xide.plugin.{Contribution, EditorSession, XidePlugin}
import org.xast.xide.ui.editor.TextEditorProvider
import org.xast.xide.ui.keymap.{Keymap, KeymapConfig, KeymapDispatcher}

final class XideApp(
   initialWorkspace: Workspace,
   plugins: List[XidePlugin],
   eventBus: EventBus,
   config: XideConfig,
) extends AppShell:

   private var frame: Option[JFrame] = None

   private val recentStore = RecentWorkspacesStore(
      XideDirs.config.resolve(RecentWorkspacesStore.fileName)
   )

   private val contributions = plugins.flatMap(_.contributions)
   private val commands = AppCommands(dispatch, () => runtime.model, () => frame)
   private val overrides = KeymapConfig.overrides(config)

   private val keymap: Keymap = withProblems(
      Keymap.empty.add(
         commands.all ++ contributions.collect { case Contribution.Menu(entries) => entries.flatMap(_.commands) }.flatten.distinct,
         overrides,
      )
   )

   private val sessions = EditorSessions(
      contributions.collect { case Contribution.FileType(provider) => provider },
      TextEditorProvider,
   )

   private val tabs = EditorTabs(sessions, dispatch)
   private val files = FileMenu(commands, keymap, dispatch)
   private val effects = AppEffects(sessions, recentStore, () => frame, () => System.exit(0))
   override val editMenu: JMenu = CommandMenus.fill(CommandMenus.menu("Edit"), commands.editMenu, keymap)
   override val pluginsMenu: JMenu = PluginsMenu.build(plugins, keymap)

   private val runtime = Runtime[AppModel, AppEvent, AppEffect](
      initial      = AppLogic.init(initialWorkspace, recentStore.load()),
      update       = AppLogic.update,
      render       = render,
      runEffect    = effects.run,
      effectFailed = AppLogic.effectFailed,
   )

   files.showRecent(runtime.model.recent)

   eventBus.subscribe(
      classOf[FileOpenRequestedEvent],
      e => if !e.file.isDirectory then dispatch(AppEvent.OpenFile(Workspace.normalize(e.file.toPath))),
   )

   def start(): Unit =
      runtime.start()

   def dispatch(event: AppEvent): Unit =
      runtime.dispatch(event)

   private def render(prev: AppModel, next: AppModel): Unit =
      tabs.render(prev, next)

      if prev.recent != next.recent then
         files.showRecent(next.recent)

      if prev.workspace != next.workspace then
         eventBus.publish(new WorkspaceChangedEvent(next.workspace))

   private def activeSession: Option[EditorSession] =
      runtime.model.activeTab.flatMap(tab => sessions.get(tab.id))

   private def withProblems(result: (Keymap, List[String])): Keymap =
      result._2.foreach(Log.error)
      result._1

   override def attach(frame: JFrame): Unit =
      this.frame = Some(frame)

      KeyboardFocusManager.getCurrentKeyboardFocusManager.addKeyEventDispatcher(
         KeymapDispatcher(
            window = () => this.frame,
            keymap = () => keymap,
            editor = () => activeSession.map(_.component.peer: Component),
         )
      )

   override def editorArea: JComponent = tabs.peer

   override def fileMenu: JMenu = files.menu

   override def workspace: Workspace = runtime.model.workspace

   override def quit(): Unit = dispatch(AppEvent.QuitRequested)

trait AppShell:
   def attach(frame: JFrame): Unit
   def editorArea: JComponent
   def fileMenu: JMenu
   def editMenu: JMenu
   def pluginsMenu: JMenu
   def workspace: Workspace
   def quit(): Unit
