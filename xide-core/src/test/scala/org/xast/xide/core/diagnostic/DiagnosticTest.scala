package org.xast.xide.core.diagnostic

class DiagnosticTest extends munit.FunSuite:

   private def at(line: Int, column: Int): TextPosition = TextPosition(line, column)

   test("a range contains its start but not its end"):
      val range = TextRange(at(1, 4), at(2, 2))

      assert(range.contains(at(1, 4)))
      assert(range.contains(at(1, 99)))
      assert(range.contains(at(2, 1)))
      assert(!range.contains(at(2, 2)))
      assert(!range.contains(at(1, 3)))

   test("an empty range contains only its position"):
      val range = TextRange(at(3, 5), at(3, 5))

      assert(range.contains(at(3, 5)))
      assert(!range.contains(at(3, 6)))
