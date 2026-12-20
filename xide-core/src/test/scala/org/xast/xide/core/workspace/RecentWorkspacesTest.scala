package org.xast.xide.core.workspace

import java.nio.file.{Files, Path}

import org.xast.xide.core.Workspace
import org.xast.xide.core.Workspace.*

class RecentWorkspacesTest extends munit.FunSuite:

   private def file(name: String): Workspace = ExistingFile(Path.of("/work", name))

   private def recent(names: String*): RecentWorkspaces =
      RecentWorkspaces(names.toVector.map(file))

   test("the newest goes first"):
      assertEquals(RecentWorkspaces.empty.add(file("a")).add(file("b")), recent("b", "a"))

   test("opening again moves to the front without a duplicate"):
      assertEquals(recent("a", "b", "c").add(file("c")), recent("c", "a", "b"))

   test("the list is limited"):
      val many = (1 to RecentWorkspaces.max + 5).foldLeft(RecentWorkspaces.empty)((r, i) => r.add(file(s"$i")))
      assertEquals(many.items.size, RecentWorkspaces.max)
      assertEquals(many.items.head, file(s"${RecentWorkspaces.max + 5}"))

   test("the latest folder skips files opened after it"):
      val folder = Directory(Path.of("/work"))
      assertEquals(RecentWorkspaces(Vector(file("a"), folder, Directory(Path.of("/old")))).latestFolder, Some(folder))
      assertEquals(recent("a", "b").latestFolder, None)

   test("only folders and existing files are listed"):
      val ignored = Vector(Blank, NewFile(Path.of("/new")), Combined(Vector(file("a"), file("b"))))
      assertEquals(ignored.foldLeft(recent("a"))(_.add(_)), recent("a"))

   test("lines keep the order, missing paths and bad lines are dropped"):
      val known = Map(
         Path.of("/work")   -> PathKind.Directory,
         Path.of("/work/a") -> PathKind.File,
      )

      val loaded = RecentWorkspaces.fromLines(
         Seq("/work/a", "", "/gone", " /work ", "bad\u0000path", "/work/a"),
         known.getOrElse(_, PathKind.Missing),
      )

      assertEquals(loaded.items, Vector(file("a"), Directory(Path.of("/work"))))

   test("the store creates its folder and reads back what it wrote"):
      val dir = Files.createTempDirectory("xide")
      val a   = Files.createFile(dir.resolve("a"))
      val b   = Files.createFile(dir.resolve("b"))

      val store = RecentWorkspacesStore(dir.resolve("missing").resolve("recent.txt"))
      assertEquals(store.load(), RecentWorkspaces.empty)

      val saved = RecentWorkspaces.empty.add(ExistingFile(a)).add(ExistingFile(b)).add(Directory(dir))
      store.save(saved)
      assertEquals(store.load(), saved)
