package org.xast.xide.core.file

import java.io.IOException
import java.nio.{ByteBuffer, CharBuffer}
import java.nio.charset.{CharacterCodingException, StandardCharsets}
import java.nio.file.{Files, Path}

import scala.util.Using

import org.xast.xide.core.editor.EditorError

object TextFile:

   private val sampleSize = 8192

   def read(path: Path): Either[EditorError, (String, TextFormat)] =
      try
         val original = Files.readString(path)
         Right((original.replace("\r\n", "\n"), TextFormat.detect(original)))
      catch
         case _: CharacterCodingException => Left(EditorError("the file is not valid UTF-8"))
         case e: IOException              => Left(EditorError(e.toString))

   def isBinary(path: Path): Boolean =
      try
         val sample = Using.resource(Files.newInputStream(path))(_.readNBytes(sampleSize))
         isBinary(sample, truncated = sample.length == sampleSize)
      catch
         case _: IOException => false

   def isBinary(bytes: Array[Byte], truncated: Boolean): Boolean =
      val decoded = StandardCharsets.UTF_8
         .newDecoder()
         .decode(ByteBuffer.wrap(bytes), CharBuffer.allocate(bytes.length), !truncated)

      bytes.contains(0.toByte) || decoded.isError

   def write(path: Path, text: String, format: TextFormat): Either[EditorError, Unit] =
      try
         val _ = Files.writeString(path, format.restore(text))
         Right(())
      catch
         case e: IOException => Left(EditorError(e.toString))
