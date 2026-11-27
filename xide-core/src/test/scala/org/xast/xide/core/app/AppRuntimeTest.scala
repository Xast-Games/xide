package org.xast.xide.core.app

import java.nio.file.Path

import scala.collection.mutable

import org.xast.xide.core.Workspace
import org.xast.xide.core.workspace.RecentWorkspaces

class AppRuntimeTest extends munit.FunSuite:

   private object SameThread extends UiThread:
      override def isCurrent: Boolean = true
      override def post(task: () => Unit): Unit = task()

   private val file = Path.of("/work/a.rs")

   private def runtime(
      workspace: Workspace,
      runEffect: (AppEffect, AppEvent => Unit) => Unit,
   ): Runtime[AppModel, AppEvent, AppEffect] =
      Runtime(
         initial      = AppLogic.init(workspace, RecentWorkspaces.empty),
         update       = AppLogic.update,
         render       = (_, _) => (),
         runEffect    = runEffect,
         effectFailed = AppLogic.effectFailed,
         thread       = SameThread,
      )

   test("open from the command line, edit, close with saving, quit"):
      val effects = mutable.ListBuffer.empty[AppEffect]

      val app = runtime(
         Workspace.ExistingFile(file),
         (effect, dispatch) =>
            effects += effect
            effect match
               case AppEffect.OpenSession(id, _)  => dispatch(AppEvent.SessionOpened(id, onDisk = true))
               case AppEffect.HandleIntent(id, intent) => dispatch(AppEvent.IntentFinished(id, intent, Right(())))
               case AppEffect.AskUnsaved(tab, _)  => dispatch(AppEvent.UnsavedAnswered(tab, Answer.Save))
               case _                             => ()
      )

      app.start()
      val tab = app.model.activeTab.get
      app.dispatch(AppEvent.DirtyChanged(tab.id, true))
      app.dispatch(AppEvent.CloseTab(tab.id))
      assertEquals(app.model.tabs, Vector.empty)

      app.dispatch(AppEvent.QuitRequested)
      assertEquals(effects.last, AppEffect.Exit)
      assertEquals(effects.count(_ == AppEffect.DisposeSession(tab.id)), 1)

   test("a broken editor plugin does not block the file"):
      var attempts = 0

      val app = runtime(
         Workspace.Blank,
         (effect, _) => effect match
            case AppEffect.OpenSession(_, _) =>
               attempts += 1
               throw RuntimeException("broken plugin")
            case _ => ()
      )

      app.dispatch(AppEvent.OpenFile(file))
      app.dispatch(AppEvent.OpenFile(file))
      assertEquals(attempts, 2)
      assertEquals(app.model.pending.size, 0)
