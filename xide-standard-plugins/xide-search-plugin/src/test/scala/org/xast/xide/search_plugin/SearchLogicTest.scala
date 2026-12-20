package org.xast.xide.search_plugin

import java.nio.file.Path

import org.xast.xide.search_plugin.SearchEvent.*

class SearchLogicTest extends munit.FunSuite:

   private val folder = Path.of("/work")
   private val line = LineMatch(0, 0, "fn main", 0, 2)

   private def found(name: String, count: Int): FileMatches =
      FileMatches(folder.resolve(name), Vector.fill(count)(line))

   private def run(events: SearchEvent*): (SearchModel, List[SearchEffect]) =
      events.foldLeft((SearchModel(), List.empty[SearchEffect])):
         case ((model, _), event) => SearchLogic.update(model, event)

   private def started(effects: List[SearchEffect]): Option[Int] =
      effects.collectFirst { case SearchEffect.Start(run, _, _, _) => run }

   test("typing only waits, the debounce asks for the search"):
      val (typed, effects) = run(FolderChanged(Some(folder)), QueryEdited("fn"))
      assertEquals(effects, List(SearchEffect.Debounce))
      assertEquals(typed.status, SearchStatus.Idle)

      val (searching, next) = SearchLogic.update(typed, SearchRequested)
      assertEquals(searching.status, SearchStatus.Running)
      assertEquals(started(next), Some(searching.run))

   test("an empty query, a bad regex and a missing folder cancel instead of searching"):
      assertEquals(run(FolderChanged(Some(folder)), SearchRequested)._2, List(SearchEffect.Cancel))

      val (invalid, effects) = run(FolderChanged(Some(folder)), QueryEdited("("), RegexToggled)
      assert(invalid.status.isInstanceOf[SearchStatus.Invalid])
      assertEquals(effects, List(SearchEffect.Cancel))

      val (nowhere, _) = run(QueryEdited("fn"), SearchRequested)
      assertEquals(nowhere.status, SearchStatus.NoFolder)
      assertEquals(nowhere.summary, "Open a folder to search its files")

   test("results of an older run are dropped"):
      val (first, _) = run(FolderChanged(Some(folder)), QueryEdited("fn"), SearchRequested)
      val (second, _) = SearchLogic.update(first, SearchRequested)
      val (stale, _) = SearchLogic.update(second, Found(first.run, Vector(found("a.rs", 2))))
      assertEquals(stale.found, Vector.empty)

      val (fresh, _) = SearchLogic.update(stale, Found(second.run, Vector(found("a.rs", 2), found("b.rs", 1))))
      assertEquals(fresh.matches, 3)
      assertEquals(fresh.summary, "3 results in 2 files")

      val (done, _) = SearchLogic.update(fresh, Finished(second.run, limited = true))
      assertEquals(done.status, SearchStatus.Done(true))
      assertEquals(done.summary, s"3 results in 2 files, stopped at ${Searcher.maxMatches}")

   test("filters count only while they are shown"):
      val (hidden, effects) = run(FolderChanged(Some(folder)), QueryEdited("fn"), IncludeEdited("*.rs"))
      assertEquals(effects, Nil)
      assertEquals(hidden.effective.include, "")

      val (shown, next) = SearchLogic.update(hidden, FilteringToggled)
      assertEquals(shown.effective.include, "*.rs")
      assert(started(next).isDefined)

   test("replacing needs finished results and starts a new search afterwards"):
      val (running, _) = run(FolderChanged(Some(folder)), QueryEdited("fn"), SearchRequested, ReplacementEdited("def"))
      assertEquals(SearchLogic.update(running, ReplaceConfirmed)._2, Nil)

      val (withResults, _) = SearchLogic.update(running, Found(running.run, Vector(found("a.rs", 1))))
      val (done, _) = SearchLogic.update(withResults, Finished(running.run, limited = false))
      val (replacing, effects) = SearchLogic.update(done, ReplaceConfirmed)

      effects match
         case List(SearchEffect.Replace(files, _, replacement, false)) =>
            assertEquals(files, Vector(folder.resolve("a.rs")))
            assertEquals(replacement, "def")
         case other => fail(s"unexpected effects $other")

      assert(!replacing.canReplace)
