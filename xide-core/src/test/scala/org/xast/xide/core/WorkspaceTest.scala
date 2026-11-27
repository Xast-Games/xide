package org.xast.xide.core

import java.nio.file.Path

import org.xast.xide.core.Workspace.*

class WorkspaceTest extends munit.FunSuite:

   private val dir = Path.of("/work")
   private val a   = Path.of("/work/a.rs")
   private val b   = Path.of("/work/b.rs")

   private def kinds(known: (Path, PathKind)*): Path => PathKind =
      path => known.toMap.getOrElse(path, PathKind.Missing)

   test("combined workspaces are equal by content"):
      val first  = Combined(Vector(Directory(dir), ExistingFile(a)))
      val second = Combined(Vector(Directory(dir), ExistingFile(a)))

      assertEquals(first, second)
      assertEquals(first.hashCode, second.hashCode)
      assertEquals(Set(first, second).size, 1)

   test("withFile starts from blank"):
      assertEquals(Blank.withFile(a, exists = true), ExistingFile(a))
      assertEquals(Blank.withFile(a, exists = false), NewFile(a))

   test("withFile adds to a folder and to a combined workspace"):
      val one = Directory(dir).withFile(a, exists = true)
      assertEquals(one, Combined(Vector(Directory(dir), ExistingFile(a))))
      assertEquals(
         one.withFile(b, exists = false),
         Combined(Vector(Directory(dir), ExistingFile(a), NewFile(b))),
      )

   test("withFile does not add the same file twice"):
      assertEquals(ExistingFile(a).withFile(a, exists = true), ExistingFile(a))
      assertEquals(NewFile(a).withFile(a, exists = true), ExistingFile(a))

      val combined = Combined(Vector(Directory(dir), ExistingFile(a)))
      assertEquals(combined.withFile(a, exists = true), combined)

   test("fileSaved turns a new file into an existing one"):
      assertEquals(NewFile(a).fileSaved(a), ExistingFile(a))
      assertEquals(NewFile(a).fileSaved(b), NewFile(a))
      assertEquals(
         Combined(Vector(Directory(dir), NewFile(a))).fileSaved(a),
         Combined(Vector(Directory(dir), ExistingFile(a))),
      )

   test("fromArgs"):
      val known = kinds(dir -> PathKind.Directory, a -> PathKind.File)

      assertEquals(Workspace.fromArgs(Nil, known), Blank)
      assertEquals(Workspace.fromArgs(Seq("/work"), known), Directory(dir))
      assertEquals(Workspace.fromArgs(Seq("/work/a.rs", "/work/../work/a.rs"), known), ExistingFile(a))
      assertEquals(
         Workspace.fromArgs(Seq("/work", "/work/a.rs", "/work/b.rs"), known),
         Combined(Vector(Directory(dir), ExistingFile(a), NewFile(b))),
      )

   test("several folders are detected"):
      assert(Combined(Vector(Directory(dir), Directory(Path.of("/other")))).hasMultipleDirs)
      assert(!Combined(Vector(Directory(dir), ExistingFile(a))).hasMultipleDirs)
