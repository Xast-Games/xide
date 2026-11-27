package org.xast.xide.core.file

class TextFormatTest extends munit.FunSuite:

   test("lf with a final newline"):
      assertEquals(TextFormat.detect("a\nb\n").restore("a\nc"), "a\nc\n")

   test("no final newline stays so"):
      assertEquals(TextFormat.detect("a\nb").restore("a\nc"), "a\nc")

   test("crlf is put back"):
      assertEquals(TextFormat.detect("a\r\nb\r\n").restore("a\nc"), "a\r\nc\r\n")

   test("mixed endings follow the majority"):
      assertEquals(TextFormat.detect("a\nb\nc\r\n").crlf, false)
      assertEquals(TextFormat.detect("a\r\nb\r\nc\n").crlf, true)

   test("an empty file and a text without newlines stay as is"):
      assertEquals(TextFormat.detect("").restore(""), "")
      assertEquals(TextFormat.detect("").restore("a"), "a")

   test("a line added at the end is kept"):
      assertEquals(TextFormat.detect("a\n").restore("a\n"), "a\n\n")
