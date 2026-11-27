package org.xast.xide.ui.app

import java.awt.{Component, KeyboardFocusManager}

import scala.collection.mutable
import scala.swing
import scala.util.control.NonFatal

import org.xast.xide.core.Workspace
import org.xast.xide.core.app.{AppEffect, AppEvent, AppLogic, AppModel, Runtime, ToolId}
import org.xast.xide.core.config.XideConfig
import org.xast.xide.core.event.{EventBus, FileOpenRequestedEvent, WorkspaceChangedEvent}
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.XideDirs
import org.xast.xide.core.workspace.RecentWorkspacesStore
import org.xast.xide.plugin.{BottomTab, Contribution, EditorSession, SideBarTool, ToolKind, XideHost, XidePlugin}
import org.xast.xide.ui.editor.TextEditorProvider
import org.xast.xide.ui.keymap.{Keymap, KeymapConfig, KeymapDispatcher}

final class XideApp(
   initialWorkspace: Workspace,
   plugins: List[XidePlugin],
   legacyTabs: List[BottomTab],
   eventBus: EventBus,
   config: XideConfig,
):

   private val recentStore = RecentWorkspacesStore(
      XideDirs.config.resolve(RecentWorkspacesStore.fileName)
   )

   private val contributions = plugins.flatMap(_.contributions)
   private val commands: AppCommands = AppCommands(dispatch, () => runtime.model, () => Some(window.frame))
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

   private val host: AppHost = AppHost(() => window.frame, config, () => runtime.model, sessions, dispatch)
   private val tools = uniqueTools(contributions.collect { case Contribution.Tool(tool) => tool })
   private val toolPanels = mutable.Map.empty[ToolId, swing.Component]

   private val tabs = EditorTabs(sessions, dispatch)
   private val files = FileMenu(commands, keymap, dispatch)

   private val window: XideWindow = XideWindow(
      editorArea = tabs,
      toolStrip  = ToolStrip(tools, clicked),
      bottomTabs = BottomTabs(contributions.collect { case Contribution.BottomPanel(tab) => tab } ++ legacyTabs, host),
      menus      = XideWindow.Menus(
         file    = files.menu,
         edit    = CommandMenus.fill(CommandMenus.menu("Edit"), commands.editMenu, keymap),
         plugins = PluginsMenu.build(plugins, keymap),
      ),
      onClose    = () => dispatch(AppEvent.QuitRequested),
   )

   private val effects = AppEffects(sessions, recentStore, () => Some(window.frame), () => System.exit(0))

   private val runtime: Runtime[AppModel, AppEvent, AppEffect] = Runtime(
      initial      = AppLogic.init(initialWorkspace, recentStore.load(), tools.find(_.openAtStart).map(_.id)),
      update       = AppLogic.update,
      render       = render,
      runEffect    = effects.run,
      effectFailed = AppLogic.effectFailed,
   )

   files.showRecent(runtime.model.recent)
   showSideBar(runtime.model)

   KeyboardFocusManager.getCurrentKeyboardFocusManager.addKeyEventDispatcher(
      KeymapDispatcher(
         window = () => Some(window.frame),
         keymap = () => keymap,
         editor = () => activeSession.map(_.component.peer: Component),
      )
   )

   eventBus.subscribe(
      classOf[FileOpenRequestedEvent],
      e => if !e.file.isDirectory then dispatch(AppEvent.OpenFile(Workspace.normalize(e.file.toPath))),
   )

   def start(): Unit =
      window.show()
      runtime.start()

   def dispatch(event: AppEvent): Unit =
      runtime.dispatch(event)

   private def render(prev: AppModel, next: AppModel): Unit =
      tabs.render(prev, next)
      host.render(prev, next)

      if prev.sideBar != next.sideBar then
         showSideBar(next)

      if prev.recent != next.recent then
         files.showRecent(next.recent)

      if prev.workspace != next.workspace then
         eventBus.publish(new WorkspaceChangedEvent(next.workspace))

   private def clicked(tool: SideBarTool): Unit = tool.kind match
      case ToolKind.Panel(_) =>
         dispatch(AppEvent.ToolClicked(tool.id))

      case ToolKind.Action(run) =>
         try
            run(host)
         catch
            case NonFatal(e) => Log.error(s"Tool `${tool.id.value}` failed", e)

   private def showSideBar(model: AppModel): Unit =
      val panel = for
         id     <- model.sideBar
         tool   <- tools.find(_.id == id)
         create <- Some(tool.kind).collect { case ToolKind.Panel(create) => create }
         panel  <- toolPanels.get(id).orElse(createPanel(tool, create))
      yield panel

      window.showSideBar(panel)

   private def createPanel(tool: SideBarTool, create: XideHost => swing.Component): Option[swing.Component] =
      try
         val panel = create(host)
         toolPanels(tool.id) = panel
         Some(panel)
      catch
         case NonFatal(e) =>
            Log.error(s"Cannot open tool `${tool.id.value}`", e)
            None

   private def uniqueTools(all: List[SideBarTool]): List[SideBarTool] =
      all.foldLeft(List.empty[SideBarTool]): (kept, tool) =>
         if kept.exists(_.id == tool.id) then
            Log.error(s"Tool `${tool.id.value}` is defined twice, the second one is skipped")
            kept
         else
            kept :+ tool

   private def activeSession: Option[EditorSession] =
      runtime.model.activeTab.flatMap(tab => sessions.get(tab.id))

   private def withProblems(result: (Keymap, List[String])): Keymap =
      result._2.foreach(Log.error)
      result._1
