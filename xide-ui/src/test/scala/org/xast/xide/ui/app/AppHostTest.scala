package org.xast.xide.ui.app

import java.nio.file.Path

import scala.collection.mutable
import scala.swing.Window

import org.xast.xide.core.Workspace
import org.xast.xide.core.app.{AppEvent, AppModel, Tab, TabId}
import org.xast.xide.core.config.XideConfig
import org.xast.xide.core.editor.EditorError
import org.xast.xide.core.workspace.RecentWorkspaces
import org.xast.xide.plugin.{ActiveEditor, Claim, EditorHost, EditorProvider, EditorSession}

class AppHostTest extends munit.FunSuite:

   private val nothing: EditorProvider = new EditorProvider:
      override def claim(file: Path): Claim = Claim.No
      override def open(file: Path, host: EditorHost): Either[EditorError, EditorSession] = Left(EditorError("none"))

   private val dir = Path.of("/work")
   private val file = Path.of("/work/a.rs")
   private val blank = AppModel(Workspace.Blank, RecentWorkspaces.empty)

   private def host(model: AppModel = blank, sent: mutable.ListBuffer[AppEvent] = mutable.ListBuffer.empty): AppHost =
      AppHost(() => null.asInstanceOf[Window], XideConfig.empty, () => model, EditorSessions(Nil, List(nothing)), sent += _)

   test("workspace listeners hear only real changes and stop after close"):
      val app = host()
      val heard = mutable.ListBuffer.empty[Workspace]
      val subscription = app.onWorkspaceChanged(heard += _)
      val folder = blank.copy(workspace = Workspace.Directory(dir))

      app.render(blank, blank)
      app.render(blank, folder)
      assertEquals(heard.toList, List(Workspace.Directory(dir)))

      subscription.close()
      app.render(folder, blank)
      assertEquals(heard.size, 1)

   test("the active editor is announced when the selected tab changes"):
      val app = host()
      val heard = mutable.ListBuffer.empty[Option[ActiveEditor]]
      val _ = app.onActiveEditorChanged(heard += _)
      val opened = blank.copy(tabs = Vector(Tab(TabId(1), file, dirty = false)), active = Some(TabId(1)))

      app.render(blank, opened.copy(active = None))
      app.render(opened.copy(active = None), opened)
      assertEquals(heard.toList, List(None))

   test("a failing listener does not stop the others"):
      val app = host()
      val heard = mutable.ListBuffer.empty[Workspace]
      val _ = app.onWorkspaceChanged(_ => throw IllegalStateException("broken plugin"))
      val _ = app.onWorkspaceChanged(heard += _)

      app.render(blank, blank.copy(workspace = Workspace.Directory(dir)))
      assertEquals(heard.size, 1)

   test("open file goes to the app as an event with a normalized path"):
      val sent = mutable.ListBuffer.empty[AppEvent]
      host(sent = sent).openFile(Path.of("/work/../work/a.rs"))
      assertEquals(sent.toList, List(AppEvent.OpenFile(file)))
