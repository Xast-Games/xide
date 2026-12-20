package org.xast.xide.ui.app

import java.awt.{Component, KeyboardFocusManager}

import scala.collection.mutable
import scala.swing
import scala.util.control.NonFatal

import org.xast.xide.core.Workspace
import org.xast.xide.core.app.{AppEffect, AppEvent, AppLogic, AppModel, Runtime, ToolId}
import org.xast.xide.core.config.{SettingsGroup, XideConfig, XideConfigStore}
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.XideDirs
import org.xast.xide.core.workspace.RecentWorkspacesStore
import org.xast.xide.plugin.{Contribution, EditorSession, MenuEntry, SideBarTool, ToolKind, XideHost, XidePlugin}
import org.xast.xide.ui.check.{CheckSettings, Checks}
import org.xast.xide.ui.navigation.Navigator
import org.xast.xide.ui.editor.{BinaryFileProvider, TextEditorProvider}
import org.xast.xide.ui.keymap.{Keymap, KeymapConfig, KeymapDispatcher}
import org.xast.xide.ui.utils.{XideStyle, XideTheme}

final class XideApp(
   initialWorkspace: Workspace,
   plugins: List[XidePlugin],
   configStore: XideConfigStore,
   config: XideConfig,
):

   private val recentStore = RecentWorkspacesStore(
      XideDirs.config.resolve(RecentWorkspacesStore.fileName)
   )

   private val contributions = plugins.flatMap(_.contributions)
   private val commands: AppCommands = AppCommands(dispatch, () => runtime.model, () => Some(window))
   private val frameTime: FrameTimeOverlay = FrameTimeOverlay(() => Some(window))
   private val overrides = KeymapConfig.overrides(config)

   private val keymap: Keymap = withProblems(
      Keymap.empty.add(
         commands.all ++ List(frameTime.command) ++ contributions.collect { case Contribution.Menu(entries) => entries.flatMap(_.commands) }.flatten.distinct,
         overrides,
      )
   )

   private val languages = contributions.collect { case Contribution.Language(support) => support }
   private val navigator = Navigator(languages)

   private val sessions = EditorSessions(
      contributions.collect { case Contribution.FileType(provider) => provider },
      List(TextEditorProvider(languages, Some(navigator)), BinaryFileProvider),
   )

   private val settings = List(
      SettingsGroup("Appearance", List(XideTheme.setting)),
      SettingsGroup("Editor", List(XideStyle.fontSize)),
      CheckSettings.group(languages),
   ) ++ contributions.collect { case Contribution.Settings(group) => group }

   private val host: AppHost = AppHost(() => window, configStore.file, () => settings, () => runtime.model, sessions, dispatch)
   private val tools = uniqueTools(contributions.collect { case Contribution.Tool(tool) => tool })
   private val toolPanels = mutable.Map.empty[ToolId, swing.Component]

   private val tabs = EditorTabs(sessions, dispatch)
   private val files = FileMenu(commands, keymap, host, dispatch)
   private val bottomTabs = BottomTabs(() => dispatch(AppEvent.BottomPanelShown(false)))

   private val window: XideWindow = XideWindow(
      editorArea = tabs,
      toolStrip  = ToolStrip(tools, clicked),
      bottomTabs = bottomTabs,
      menus      = XideWindow.Menus(
         file    = files.menu,
         edit    = CommandMenus.fill(CommandMenus.menu("Edit"), commands.editMenu, keymap, host),
         view    = CommandMenus.fill(CommandMenus.menu("View"), List(MenuEntry.Item(commands.toggleBottomPanel), MenuEntry.Separator, MenuEntry.Item(frameTime.command)), keymap, host),
         plugins = PluginsMenu.build(plugins, keymap, host),
      ),
      onClose    = () => dispatch(AppEvent.QuitRequested),
      toggleBottomPanel = () => Keymap.run(commands.toggleBottomPanel, host),
   )

   private val effects = AppEffects(sessions, recentStore, configStore, Checks(languages, () => runtime.model.config, navigator.isLibrary), () => Some(window), () => System.exit(0))

   private val runtime: Runtime[AppModel, AppEvent, AppEffect] = Runtime(
      initial      = AppLogic.init(initialWorkspace, recentStore.load(), tools.find(_.openAtStart).map(_.id), config, Some(Workspace.normalize(configStore.file))),
      update       = AppLogic.update,
      render       = render,
      runEffect    = effects.run,
      effectFailed = AppLogic.effectFailed,
   )

   files.showRecent(runtime.model.recent)
   showSideBar(runtime.model)
   bottomTabs.open(contributions.collect { case Contribution.BottomPanel(tab) => tab }, host)

   KeyboardFocusManager.getCurrentKeyboardFocusManager.addKeyEventDispatcher(
      KeymapDispatcher(
         window = () => Some(window.peer),
         keymap = () => keymap,
         editor = () => activeSession.toList.flatMap(session => (session.component :: session.panels).map(_.peer: Component)),
         host   = host,
      )
   )

   def start(): Unit =
      window.open()
      runtime.start()

   def dispatch(event: AppEvent): Unit =
      runtime.dispatch(event)

   private def render(prev: AppModel, next: AppModel): Unit =
      tabs.render(prev, next)
      showProblems(prev, next)
      host.render(prev, next)

      if prev.sideBar != next.sideBar then
         showSideBar(next)

      if prev.bottomPanel != next.bottomPanel then
         window.showBottomPanel(next.bottomPanel)

      if prev.recent != next.recent then
         files.showRecent(next.recent)

   private def showProblems(prev: AppModel, next: AppModel): Unit =
      val sources = prev.problems.sources ++ next.problems.sources

      next.tabs.foreach: tab =>
         if prev.tab(tab.id).isEmpty || prev.problems.of(tab.file) != next.problems.of(tab.file) then
            sessions.get(tab.id).foreach: session =>
               sources.foreach(source => session.showDiagnostics(source, next.problems.of(source, tab.file)))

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
