package org.xast.xide.ui.syntax

import java.awt.Color

import io.github.treesitter.jtreesitter.Point

class HighlightTest extends munit.FunSuite:

   private val red = Color(0xff0000)
   private val blue = Color(0x0000ff)

   test("lines know where they start and end"):
      val lines = Lines.of("ab\n\ncde")

      assertEquals(lines.count, 3)
      assertEquals((0 until 3).map(line => (lines.start(line), lines.end(line))), Vector((0, 2), (3, 3), (4, 7)))

   test("an inner capture wins over the outer one"):
      val lines = Lines.of("\"a\\nb\"")
      val captures = List(Capture(0, 6, 5, Some(red)), Capture(2, 4, 9, Some(blue)))

      assertEquals(
         Highlight.lines(captures, lines, 0, 1)(0),
         Vector(Highlight(0, 2, red), Highlight(2, 4, blue), Highlight(4, 6, red)),
      )

   test("for the same node the first pattern wins, even without a color"):
      val lines = Lines.of("Foo")

      assertEquals(Highlight.lines(List(Capture(0, 3, 2, Some(red)), Capture(0, 3, 1, Some(blue))), lines, 0, 1)(0), Vector(Highlight(0, 3, blue)))
      assertEquals(Highlight.lines(List(Capture(0, 3, 2, Some(red)), Capture(0, 3, 1, None)), lines, 0, 1)(0), Vector())

   test("a capture over several lines is split by line and cut to the range"):
      val lines = Lines.of("a /* b\nc */ d\ne")
      val highlights = Highlight.lines(List(Capture(2, 11, 0, Some(red))), lines, 1, 3)

      assertEquals(highlights, Map(1 -> Vector(Highlight(0, 4, red)), 2 -> Vector()))

   test("theme falls back to the shorter capture name"):
      val theme = SyntaxTheme(Map("function" -> red, "function.macro" -> blue))

      assertEquals(theme.color("function.method"), Some(red))
      assertEquals(theme.color("function.macro"), Some(blue))
      assertEquals(theme.color("punctuation.bracket"), None)

   test("a change is the part between the common prefix and suffix"):
      assertEquals(Change.between("abc", "abc"), None)
      assertEquals(Change.between("abc", "abXc"), Some(Change(2, 2, 3)))
      assertEquals(Change.between("aaa", "aa"), Some(Change(2, 3, 2)))
      assertEquals(Change.between("", "fn"), Some(Change(0, 0, 2)))
      assertEquals(Change.between("a\nb", "b"), Some(Change(0, 2, 0)))

   test("offsets after a change move with the text, offsets inside it go to its start"):
      val change = Change.between("let a = 1;", "let abc = 1;").get

      assertEquals(List(0, 4, 5, 8).map(change.shift), List(0, 4, 7, 10))
      assertEquals(Change.between("a = 12345;", "a = 9;").get.shift(6), 4)

   test("a position becomes an offset within its line"):
      val lines = Lines.of("ab\ncde")

      assertEquals(List(lines.offset(0, 1), lines.offset(0, 9), lines.offset(1, 2), lines.offset(5, 0)), List(1, 2, 5, 6))
      assertEquals(List(lines.line(2), lines.line(3), lines.line(6)), List(0, 1, 1))

   test("points count UTF-16 bytes from the line start"):
      val lines = Lines.of("ab\nтекст")

      assertEquals(lines.point(1), Point(0, 2))
      assertEquals(lines.point(3), Point(1, 0))
      assertEquals(lines.point(8), Point(1, 10))

   test("platform names"):
      assertEquals(NativeLibrary.platformFor("Linux", "amd64"), "linux-x86_64")
      assertEquals(NativeLibrary.platformFor("Mac OS X", "aarch64"), "macos-aarch64")
      assertEquals(NativeLibrary.platformFor("Windows 11", "amd64"), "windows-x86_64")
