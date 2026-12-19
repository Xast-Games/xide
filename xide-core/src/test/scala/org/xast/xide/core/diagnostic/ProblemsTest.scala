package org.xast.xide.core.diagnostic

import java.nio.file.Path

class ProblemsTest extends munit.FunSuite:

   private val root = Path.of("/work")
   private val main = Path.of("/work/src/main.rs")
   private val shapes = Path.of("/work/src/geometry/shapes.rs")
   private val cargo = ProblemOrigin("cargo", root)
   private val clippy = ProblemOrigin("clippy", root)

   private def problem(severity: Severity, message: String = "problem"): Diagnostic =
      Diagnostic(TextRange(TextPosition(0, 0), TextPosition(0, 1)), severity, message)

   test("a new result replaces the old one of the same origin only"):
      val problems = Problems.empty
         .updated(cargo, Map(main -> Vector(problem(Severity.Error, "old"))))
         .updated(clippy, Map(main -> Vector(problem(Severity.Warning))))
         .updated(cargo, Map(shapes -> Vector(problem(Severity.Error, "new"))))

      assertEquals(problems.of("cargo", main), Vector.empty)
      assertEquals(problems.of("cargo", shapes).map(_.message), Vector("new"))
      assertEquals(problems.of(main).map(_.severity), Vector(Severity.Warning))
      assertEquals(problems.sources, Set("cargo", "clippy"))

   test("an empty result forgets the origin"):
      val problems = Problems.empty
         .updated(cargo, Map(main -> Vector(problem(Severity.Error))))
         .updated(cargo, Map.empty)

      assertEquals(problems, Problems.empty)

   test("folders get the worst mark of their files, notes mark nothing"):
      val problems = Problems.empty.updated(cargo, Map(
         main   -> Vector(problem(Severity.Warning), problem(Severity.Error)),
         shapes -> Vector(problem(Severity.Warning), problem(Severity.Info)),
         Path.of("/work/build.rs") -> Vector(problem(Severity.Info)),
      ))

      val marks = problems.marks
      assertEquals(marks.get(main), Some(Severity.Error))
      assertEquals(marks.get(shapes), Some(Severity.Warning))
      assertEquals(marks.get(Path.of("/work/src/geometry")), Some(Severity.Warning))
      assertEquals(marks.get(Path.of("/work/src")), Some(Severity.Error))
      assertEquals(marks.get(root), Some(Severity.Error))
      assertEquals(marks.get(Path.of("/work/build.rs")), None)
      assertEquals(problems.count(Severity.Warning), 2)
