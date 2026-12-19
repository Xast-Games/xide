package org.xast.xide.problems_plugin

import java.nio.file.Path

import org.xast.xide.core.diagnostic.{Diagnostic, ProblemOrigin, Problems, Severity, TextPosition, TextRange}

class ProblemsTest extends munit.FunSuite:

   private def problem(severity: Severity, line: Int): Diagnostic =
      Diagnostic(TextRange(TextPosition(line, 0), TextPosition(line, 1)), severity, s"$severity at $line")

   test("the tab counts errors up to 99"):
      assertEquals(List(0, 7, 99, 100, 1234).map(ProblemsLabel.count), List("0", "7", "99", "99+", "99+"))

   test("errors come first, then files and lines in order"):
      val a = Path.of("/work/a.rs")
      val b = Path.of("/work/b.rs")

      val problems = Problems.empty.updated(ProblemOrigin("cargo", Path.of("/work")), Map(
         b -> Vector(problem(Severity.Warning, 1), problem(Severity.Error, 9)),
         a -> Vector(problem(Severity.Warning, 5), problem(Severity.Warning, 2)),
      ))

      assertEquals(
         Problem.all(problems).map(p => (p.file, p.diagnostic.range.start.line)),
         Vector(b -> 9, a -> 2, a -> 5, b -> 1),
      )
