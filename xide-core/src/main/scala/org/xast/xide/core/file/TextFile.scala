package org.xast.xide.core.file

import java.io.IOException
import java.nio.charset.CharacterCodingException
import java.nio.file.{Files, Path}

import org.xast.xide.core.editor.EditorError

object TextFile:

   def read(path: Path): Either[EditorError, (String, TextFormat)] =
      try
         val original = Files.readString(path)
         Right((original.replace("\r\n", "\n"), TextFormat.detect(original)))
      catch
         case _: CharacterCodingException => Left(EditorError("the file is not valid UTF-8"))
         case e: IOException              => Left(EditorError(e.toString))

   def write(path: Path, text: String, format: TextFormat): Either[EditorError, Unit] =
      try
         val _ = Files.writeString(path, format.restore(text))
         Right(())
      catch
         case e: IOException => Left(EditorError(e.toString))
