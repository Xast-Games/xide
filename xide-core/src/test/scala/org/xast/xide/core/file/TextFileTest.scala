package org.xast.xide.core.file

import java.nio.file.{Files, Path}

import org.xast.xide.core.editor.EditorError

class TextFileTest extends munit.FunSuite:

   private val dir = FunFixture[Path](
      setup    = _ => Files.createTempDirectory("xide"),
      teardown = _ => (),
   )

   dir.test("a crlf file comes back as it was"): dir =>
      val path = Files.writeString(dir.resolve("a.txt"), "one\r\ntwo\r\n")
      val (text, format) = TextFile.read(path).toOption.get
      assertEquals(text, "one\ntwo\n")

      assertEquals(TextFile.write(path, "one\ntwoX", format), Right(()))
      assertEquals(Files.readString(path), "one\r\ntwoX\r\n")

   dir.test("a file that is not UTF-8 is not opened"): dir =>
      val path = Files.write(dir.resolve("a.bin"), Array[Byte](0x50, 0xff.toByte, 0xfe.toByte))
      assertEquals(TextFile.read(path).map(_ => ()), Left(EditorError("the file is not valid UTF-8")))

   dir.test("errors become values"): dir =>
      assert(TextFile.read(dir.resolve("missing")).isLeft)
      assert(TextFile.write(dir.resolve("missing").resolve("a.txt"), "a", TextFormat.detect("")).isLeft)
