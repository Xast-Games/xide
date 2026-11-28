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

   test("text in UTF-8 is not binary"):
      assert(!TextFile.isBinary("fn main() {}\nпривет\n".getBytes("UTF-8"), truncated = false))
      assert(!TextFile.isBinary(Array.emptyByteArray, truncated = false))

   test("a zero byte or broken UTF-8 makes a file binary"):
      assert(TextFile.isBinary(Array[Byte](0x50, 0x4b, 0x03, 0x04, 0x00, 0x00), truncated = false))
      assert(TextFile.isBinary(Array[Byte](0x50, 0xff.toByte, 0xfe.toByte), truncated = false))

   test("a letter cut at the end of the sample is not a reason to call it binary"):
      val cut = "aп".getBytes("UTF-8").dropRight(1)

      assert(!TextFile.isBinary(cut, truncated = true))
      assert(TextFile.isBinary(cut, truncated = false))

   dir.test("files on disk are checked by their beginning"): dir =>
      val text = Files.writeString(dir.resolve("a.rs"), "fn main() {}\n")
      val glb = Files.write(dir.resolve("a.glb"), Array[Byte](0x67, 0x6c, 0x54, 0x46, 0x02, 0x00, 0x00, 0x00))

      assert(!TextFile.isBinary(text))
      assert(TextFile.isBinary(glb))
      assert(!TextFile.isBinary(dir.resolve("missing")))

   dir.test("errors become values"): dir =>
      assert(TextFile.read(dir.resolve("missing")).isLeft)
      assert(TextFile.write(dir.resolve("missing").resolve("a.txt"), "a", TextFormat.detect("")).isLeft)
