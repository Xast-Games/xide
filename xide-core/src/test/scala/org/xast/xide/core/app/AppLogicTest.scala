package org.xast.xide.core.app

import java.nio.file.Path

import scala.util.Random

import org.xast.xide.core.Workspace
import org.xast.xide.core.config.{ConfigField, ConfigValue, XideConfig}
import org.xast.xide.core.diagnostic.{Diagnostic, ProblemOrigin, Severity, TextPosition, TextRange}
import org.xast.xide.core.editor.{EditorError, Intent}
import org.xast.xide.core.workspace.RecentWorkspaces

class AppLogicTest extends munit.FunSuite:

   private val a = Path.of("/work/a.rs")
   private val b = Path.of("/work/b.rs")
   private val dir = Path.of("/work")
   private val error = EditorError("no space")

   private val blank: AppModel = AppModel(Workspace.Blank, RecentWorkspaces.empty)

   private def run(model: AppModel, events: AppEvent*): Effectful[AppModel] =
      events.foldLeft(Effectful.pure(model)) { case ((current, effects), event) =>
         val (next, newEffects) = AppLogic.update(current, event)
         (next, effects ++ newEffects)
      }

   private def opened(files: Path*): AppModel =
      files.foldLeft(blank): (model, file) =>
         val (next, _) = run(model, AppEvent.OpenFile(file))
         val id = next.pending.keys.head
         run(next, AppEvent.SessionOpened(id, onDisk = true))._1

   private def dirty(model: AppModel, files: Path*): AppModel =
      run(model, files.map(file => AppEvent.DirtyChanged(model.tabOf(file).get.id, true))*)._1

   private def tab(model: AppModel, file: Path): Tab =
      model.tabOf(file).get

   private def save(tab: Tab): AppEffect =
      AppEffect.HandleIntent(tab.id, Intent.Save)

   private def ask(tab: Tab): AppEffect =
      AppEffect.AskUnsaved(tab.id, tab.file)

   private def dispose(tab: Tab): AppEffect =
      AppEffect.DisposeSession(tab.id)

   test("opening a file adds an active tab"):
      val (pending, effects) = run(blank, AppEvent.OpenFile(a))
      val id = pending.pending.keys.head
      assertEquals(effects, List(AppEffect.OpenSession(id, a)))
      assertEquals(pending.tabs, Vector.empty)

      val (model, saved) = run(pending, AppEvent.SessionOpened(id, onDisk = true))
      assertEquals(model.tabs.map(_.file), Vector(a))
      assertEquals(model.active, Some(tab(model, a).id))
      assertEquals(model.pending.size, 0)
      assertEquals(model.recent.items, Vector(Workspace.ExistingFile(a)))
      assertEquals(saved, List(AppEffect.Check(a, CheckTrigger.Opened), AppEffect.SaveRecent(model.recent)))

   test("a file being opened is not opened twice"):
      val (_, effects) = run(blank, AppEvent.OpenFile(a), AppEvent.OpenFile(a))
      assertEquals(effects.size, 1)

   test("an opened file is only selected"):
      val model = opened(a, b)
      val (next, effects) = run(model, AppEvent.OpenFile(a))
      assertEquals(next.tabs, model.tabs)
      assertEquals(next.active, Some(tab(model, a).id))
      assertEquals(next.recent.items.head, Workspace.ExistingFile(a))
      assertEquals(effects, List(AppEffect.SaveRecent(next.recent)))

   test("a failed opening leaves no tab and can be repeated"):
      val (pending, _) = run(blank, AppEvent.OpenFile(a))
      val id = pending.pending.keys.head
      val (failed, effects) = run(pending, AppEvent.SessionOpenFailed(id, error))
      assertEquals(failed.tabs, Vector.empty)
      assertEquals(effects, List(AppEffect.ReportError("Cannot open `/work/a.rs`: no space")))

      val (again, retry) = run(failed, AppEvent.OpenFile(a))
      assertEquals(retry, List(AppEffect.OpenSession(again.pending.keys.head, a)))
      assertNotEquals(again.pending.keys.head, id)

   test("an unknown session is disposed"):
      val (model, effects) = run(blank, AppEvent.SessionOpened(TabId(42), onDisk = true))
      assertEquals(model, blank)
      assertEquals(effects, List(AppEffect.DisposeSession(TabId(42))))

   test("a repeated answer does not dispose an open session"):
      val model = opened(a)
      val (next, effects) = run(model, AppEvent.SessionOpened(tab(model, a).id, onDisk = true))
      assertEquals(next, model)
      assertEquals(effects, Nil)

   test("a new file is dirty and not recent until it is saved"):
      val (pending, _) = run(blank, AppEvent.FileChosen(a, exists = false))
      val (model, _) = run(pending, AppEvent.SessionOpened(pending.pending.keys.head, onDisk = false))
      assert(tab(model, a).dirty)
      assertEquals(model.workspace, Workspace.NewFile(a))
      assertEquals(model.recent, RecentWorkspaces.empty)

      val (saved, effects) = run(model, AppEvent.IntentFinished(tab(model, a).id, Intent.Save, Right(())))
      assert(!tab(saved, a).dirty)
      assertEquals(saved.workspace, Workspace.ExistingFile(a))
      assertEquals(effects, List(AppEffect.Check(a, CheckTrigger.Saved), AppEffect.SaveRecent(RecentWorkspaces(Vector(Workspace.ExistingFile(a))))))

   test("a changed setting is written, an unchanged one is not"):
      val field = ConfigField("Size", ConfigValue.Integer(18))
      val (changed, effects) = run(blank, AppEvent.SettingChanged("editor", "fontSize", Some(field)))
      assertEquals(changed.config.field("editor", "fontSize"), Some(field))
      assertEquals(effects, List(AppEffect.WriteConfig(changed.config)))

      assertEquals(run(changed, AppEvent.SettingChanged("editor", "fontSize", Some(field)))._2, Nil)
      assertEquals(run(changed, AppEvent.SettingChanged("editor", "fontSize", None))._1.config, XideConfig.empty)

   test("saving the config file in an editor loads it again"):
      val model = opened(a).copy(configFile = Some(a))
      val (_, effects) = run(model, AppEvent.IntentFinished(tab(model, a).id, Intent.Save, Right(())))
      assert(effects.contains(AppEffect.LoadConfig), effects.toString)

      val loaded = XideConfig.empty.updated("search", "maxResults", Some(ConfigField("", ConfigValue.Integer(10))))
      assertEquals(run(model, AppEvent.ConfigLoaded(loaded)), (model.copy(config = loaded), Nil))

   test("closing picks the right one of two files with the same name"):
      val first = Path.of("/one/level.gltf")
      val second = Path.of("/two/level.gltf")
      val model = opened(first, second)
      val (next, effects) = run(model, AppEvent.CloseTab(tab(model, second).id))
      assertEquals(next.tabs.map(_.file), Vector(first))
      assertEquals(effects, List(dispose(tab(model, second))))

   test("closing the active tab selects its neighbour"):
      val c = Path.of("/work/c.rs")
      val model = opened(a, b, c)

      val (middle, _) = run(model, AppEvent.TabSelected(tab(model, b).id), AppEvent.CloseTab(tab(model, b).id))
      assertEquals(middle.activeTab.map(_.file), Some(c))

      val (last, _) = run(middle, AppEvent.CloseTab(tab(model, c).id))
      assertEquals(last.activeTab.map(_.file), Some(a))

      val (none, _) = run(last, AppEvent.CloseTab(tab(model, a).id))
      assertEquals(none.active, None)

   test("closing an inactive tab keeps the active one"):
      val model = opened(a, b)
      val (next, _) = run(model, AppEvent.CloseTab(tab(model, a).id))
      assertEquals(next.active, model.active)

   test("closing a dirty tab asks and shows it"):
      val model = dirty(opened(a, b), a)
      val (next, effects) = run(model, AppEvent.CloseTab(tab(model, a).id))
      assertEquals(next.tabs, model.tabs)
      assertEquals(next.active, Some(tab(model, a).id))
      assertEquals(effects, List(ask(tab(model, a))))

   test("discard closes the tab"):
      val model = dirty(opened(a), a)
      val id = tab(model, a).id
      val (next, effects) = run(model, AppEvent.CloseTab(id), AppEvent.UnsavedAnswered(id, Answer.Discard))
      assertEquals(next.tabs, Vector.empty)
      assertEquals(next.closing, None)
      assertEquals(effects, List(ask(tab(model, a)), dispose(tab(model, a))))

   test("cancel keeps the tab, and it can be closed again"):
      val model = dirty(opened(a), a)
      val id = tab(model, a).id
      val (next, _) = run(model, AppEvent.CloseTab(id), AppEvent.UnsavedAnswered(id, Answer.Cancel))
      assertEquals(next, model)
      assertEquals(run(next, AppEvent.CloseTab(id))._2, List(ask(tab(model, a))))

   test("save closes the tab only after it is saved"):
      val model = dirty(opened(a), a)
      val id = tab(model, a).id
      val (saving, effects) = run(model, AppEvent.CloseTab(id), AppEvent.UnsavedAnswered(id, Answer.Save))
      assertEquals(saving.tabs, model.tabs)
      assertEquals(effects, List(ask(tab(model, a)), save(tab(model, a))))

      val (closed, last) = run(saving, AppEvent.IntentFinished(id, Intent.Save, Right(())))
      assertEquals(closed.tabs, Vector.empty)
      assertEquals(last, List(AppEffect.Check(a, CheckTrigger.Saved), dispose(tab(model, a))))

   test("a failed save stops closing"):
      val model = dirty(opened(a), a)
      val id = tab(model, a).id
      val (next, effects) = run(
         model,
         AppEvent.CloseTab(id),
         AppEvent.UnsavedAnswered(id, Answer.Save),
         AppEvent.IntentFinished(id, Intent.Save, Left(error)),
      )
      assertEquals(next, model)
      assertEquals(effects.last, AppEffect.ReportError("Cannot save `/work/a.rs`: no space"))

   test("a stale answer is ignored"):
      val model = dirty(opened(a), a)
      val (next, effects) = run(model, AppEvent.UnsavedAnswered(tab(model, a).id, Answer.Discard))
      assertEquals(next, model)
      assertEquals(effects, Nil)

   test("save touches the active tab, save all the dirty ones"):
      val model = dirty(opened(a, b), a)
      assertEquals(run(model, AppEvent.IntentRequested(Intent.Save))._2, List(save(tab(model, b))))
      assertEquals(run(model, AppEvent.SaveAll)._2, List(save(tab(model, a))))
      assertEquals(run(blank, AppEvent.IntentRequested(Intent.Save))._2, Nil)

   test("intents go to the active tab, save goes the save way"):
      val model = opened(a, b)
      assertEquals(
         run(model, AppEvent.IntentRequested(Intent.Undo))._2,
         List(AppEffect.HandleIntent(tab(model, b).id, Intent.Undo)),
      )
      assertEquals(run(model, AppEvent.IntentRequested(Intent.Save))._2, List(save(tab(model, b))))
      assertEquals(run(blank, AppEvent.IntentRequested(Intent.Copy))._2, Nil)

   test("a failed editor action is reported, a finished one changes nothing"):
      val model = dirty(opened(a), a)
      val id = tab(model, a).id
      assertEquals(
         run(model, AppEvent.IntentFinished(id, Intent.Paste, Left(error))),
         (model, List(AppEffect.ReportError("Cannot do Paste in `/work/a.rs`: no space"))),
      )
      assertEquals(run(model, AppEvent.IntentFinished(id, Intent.Paste, Right(()))), Effectful.pure(model))

   test("a tool button opens its panel, closes it on the second click, switches to another one"):
      val (search, files) = (ToolId("search"), ToolId("files"))
      val opened = run(blank, AppEvent.ToolClicked(search))
      assertEquals(opened, Effectful.pure(blank.copy(sideBar = Some(search))))
      assertEquals(run(opened._1, AppEvent.ToolClicked(files))._1.sideBar, Some(files))
      assertEquals(run(opened._1, AppEvent.ToolClicked(search))._1.sideBar, None)
      assertEquals(AppLogic.init(Workspace.Blank, RecentWorkspaces.empty, Some(files))._1.sideBar, Some(files))
      assertEquals(run(opened._1, AppEvent.ToolShown(search))._1.sideBar, Some(search))
      assertEquals(run(blank, AppEvent.ToolShown(files))._1.sideBar, Some(files))

   test("a dragged tab moves to the place it is dropped on and stays active"):
      val c = Path.of("/work/c.rs")
      val model = opened(a, b, c)
      val moved = run(model, AppEvent.TabMoved(tab(model, c).id, 0))._1
      assertEquals(moved.tabs.map(_.file), Vector(c, a, b))
      assertEquals(moved.active, model.active)
      assertEquals(run(moved, AppEvent.TabMoved(tab(model, c).id, 9))._1.tabs.map(_.file), Vector(a, b, c))

   test("the bottom panel is shown at start and can be hidden"):
      assert(blank.bottomPanel)
      assertEquals(run(blank, AppEvent.BottomPanelShown(false)), Effectful.pure(blank.copy(bottomPanel = false)))

   test("quit without changes"):
      val model = opened(a, b)
      val (_, effects) = run(model, AppEvent.QuitRequested)
      assertEquals(effects, List(dispose(tab(model, a)), dispose(tab(model, b)), AppEffect.Exit))

   test("quit asks about every dirty tab in turn"):
      val c = Path.of("/work/c.rs")
      val model = dirty(opened(a, b, c), a, c)
      val (ta, tb, tc) = (tab(model, a), tab(model, b), tab(model, c))

      val (first, askA) = run(model, AppEvent.QuitRequested)
      assertEquals(askA, List(ask(ta)))

      val (second, askC) = run(first, AppEvent.UnsavedAnswered(ta.id, Answer.Discard))
      assertEquals(askC, List(ask(tc)))
      assertEquals(second.tabs, model.tabs)

      val (third, saveC) = run(second, AppEvent.UnsavedAnswered(tc.id, Answer.Save))
      assertEquals(saveC, List(save(tc)))

      val (_, exit) = run(third, AppEvent.IntentFinished(tc.id, Intent.Save, Right(())))
      assertEquals(exit, List(dispose(ta), dispose(tb), dispose(tc), AppEffect.Exit))

   test("cancelled or failed quit keeps everything"):
      val model = dirty(opened(a, b), a, b)
      val id = tab(model, a).id
      val (cancelled, _) = run(
         model,
         AppEvent.QuitRequested,
         AppEvent.UnsavedAnswered(id, Answer.Discard),
         AppEvent.UnsavedAnswered(tab(model, b).id, Answer.Cancel),
      )
      assertEquals(cancelled.tabs, model.tabs)
      assertEquals(cancelled.closing, None)

      val (failed, effects) = run(
         model,
         AppEvent.QuitRequested,
         AppEvent.UnsavedAnswered(id, Answer.Save),
         AppEvent.IntentFinished(id, Intent.Save, Left(error)),
      )
      assertEquals(failed.closing, None)
      assert(!effects.contains(AppEffect.Exit))

   test("close and quit wait for the open question"):
      val model = dirty(opened(a, b), a)
      val (asked, _) = run(model, AppEvent.CloseTab(tab(model, a).id))
      assertEquals(run(asked, AppEvent.QuitRequested), Effectful.pure(asked))
      assertEquals(run(asked, AppEvent.CloseTab(tab(model, b).id)), Effectful.pure(asked))

   test("choosing a folder changes the workspace"):
      val (model, effects) = run(blank, AppEvent.FolderChosen(dir))
      assertEquals(model.workspace, Workspace.Directory(dir))
      assertEquals(effects, List(AppEffect.SaveRecent(model.recent)))
      assertEquals(run(model, AppEvent.FolderChosen(dir)), Effectful.pure(model))

   test("choosing a file adds it to the workspace and opens it"):
      val (folder, _) = run(blank, AppEvent.FolderChosen(dir))
      val (model, effects) = run(folder, AppEvent.FileChosen(a, exists = true))
      val workspace = Workspace.Combined(Vector(Workspace.Directory(dir), Workspace.ExistingFile(a)))
      assertEquals(model.workspace, workspace)
      assertEquals(effects, List(AppEffect.OpenSession(model.pending.keys.head, a)))

   test("the recent list can be cleared"):
      val (model, effects) = run(opened(a), AppEvent.RecentCleared)
      assertEquals(model.recent, RecentWorkspaces.empty)
      assertEquals(effects, List(AppEffect.SaveRecent(RecentWorkspaces.empty)))

   test("init opens the files of the workspace"):
      val workspace = Workspace.Combined(
         Vector(Workspace.Directory(dir), Workspace.ExistingFile(a), Workspace.NewFile(b))
      )
      val (model, effects) = AppLogic.init(workspace, RecentWorkspaces.empty)
      assertEquals(model.recent.items, Vector(Workspace.Directory(dir)))
      assertEquals(
         effects.collect { case AppEffect.OpenSession(_, file) => file },
         List(a, b),
      )
      assertEquals(
         AppLogic.init(Workspace.Blank, RecentWorkspaces.empty),
         Effectful.pure(blank),
      )

   test("a file opened at a position is revealed in its tab, new or open"):
      val at = TextPosition(6, 20)

      val (pending, effects) = run(blank, AppEvent.OpenFile(a, Some(at)))
      val id = pending.pending.keys.head
      assertEquals(effects, List(AppEffect.OpenSession(id, a), AppEffect.Reveal(id, at)))

      val model = opened(a, b)
      val (_, again) = run(model, AppEvent.OpenFile(a, Some(at)))
      assert(again.contains(AppEffect.Reveal(tab(model, a).id, at)), again)

   test("a new file is checked once it is on disk"):
      val (pending, _) = run(blank, AppEvent.FileChosen(a, exists = false))
      val (_, effects) = run(pending, AppEvent.SessionOpened(pending.pending.keys.head, onDisk = false))
      assertEquals(effects.collect { case check: AppEffect.Check => check }, Nil)

   test("a file saved while its tab closes is checked, one saved on quit is not"):
      val model = dirty(opened(a), a)
      val id = tab(model, a).id

      val (closing, _) = run(model, AppEvent.CloseTab(id), AppEvent.UnsavedAnswered(id, Answer.Save))
      val (closed, effects) = run(closing, AppEvent.IntentFinished(id, Intent.Save, Right(())))
      assertEquals(closed.tabs, Vector.empty)
      assertEquals(effects.collect { case check: AppEffect.Check => check }, List(AppEffect.Check(a, CheckTrigger.Saved)))

      val (quitting, _) = run(model, AppEvent.QuitRequested, AppEvent.UnsavedAnswered(id, Answer.Save))
      val (_, onQuit) = run(quitting, AppEvent.IntentFinished(id, Intent.Save, Right(())))
      assertEquals(onQuit.collect { case check: AppEffect.Check => check }, Nil)
      assert(onQuit.contains(AppEffect.Exit))

   test("a finished check replaces the problems of its root, a failed one is reported"):
      val origin = ProblemOrigin("cargo", dir)
      val problem = Diagnostic(TextRange(TextPosition(1, 2), TextPosition(1, 5)), Severity.Error, "mismatched types")

      val (found, _) = run(blank, AppEvent.CheckFinished(origin, Right(Map(a -> Vector(problem)))))
      assertEquals(found.problems.of(a), Vector(problem))

      val (fixed, _) = run(found, AppEvent.CheckFinished(origin, Right(Map.empty)))
      assertEquals(fixed.problems.of(a), Vector.empty)

      val (failed, effects) = run(found, AppEvent.CheckFinished(origin, Left("no cargo")))
      assertEquals(failed, found)
      assertEquals(effects, List(AppEffect.ReportError("cargo failed in `/work`: no cargo")))

   test("an unchanged dirty flag keeps the model"):
      val model = dirty(opened(a), a)
      assert(run(model, AppEvent.DirtyChanged(tab(model, a).id, true))._1 eq model)

   test("random messages keep the model consistent"):
      val files = Vector(a, b, Path.of("/work/c.rs"), Path.of("/other/a.rs"))

      for seed <- 1 to 200 do
         val random = Random(seed)

         def anyTab(): TabId = TabId(random.nextInt(20).toLong)
         def anyFile(): Path = files(random.nextInt(files.size))
         def result(): Either[EditorError, Unit] = if random.nextBoolean() then Right(()) else Left(error)

         def anyEvent(model: AppModel): AppEvent = random.nextInt(10) match
            case 0 => AppEvent.OpenFile(anyFile())
            case 1 => AppEvent.FileChosen(anyFile(), random.nextBoolean())
            case 2 => AppEvent.SessionOpened(model.pending.keys.headOption.getOrElse(anyTab()), random.nextBoolean())
            case 3 => AppEvent.SessionOpenFailed(anyTab(), error)
            case 4 => AppEvent.DirtyChanged(anyTab(), random.nextBoolean())
            case 5 => AppEvent.CloseTab(anyTab())
            case 6 => AppEvent.UnsavedAnswered(model.closing.flatMap(_.current).getOrElse(anyTab()), Answer.values(random.nextInt(3)))
            case 7 => AppEvent.IntentFinished(anyTab(), Intent.values(random.nextInt(Intent.values.length)), result())
            case 8 => AppEvent.TabSelected(anyTab())
            case _ => if random.nextInt(5) == 0 then AppEvent.QuitRequested else AppEvent.SaveAll

         val _ = (1 to 200).foldLeft(blank): (model, _) =>
            val event = anyEvent(model)
            val (next, _) = AppLogic.update(model, event)
            val clue = s"seed $seed, $event"

            assertEquals(next.tabs.map(_.file).distinct, next.tabs.map(_.file), clue)
            assertEquals(next.active.isDefined, next.tabs.nonEmpty, clue)
            assert(next.active.forall(id => next.tab(id).isDefined), clue)
            assert(next.closing.forall(_.current.exists(id => next.tab(id).isDefined)), clue)
            assert(next.pending.values.forall(file => next.tabOf(file).isEmpty), clue)
            assert(next.pending.keys.forall(id => next.tab(id).isEmpty), clue)
            next
