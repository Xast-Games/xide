package org.xast.xide.core.file

final case class TextFormat(
   crlf: Boolean,
   finalNewline: Boolean,
):

   def restore(text: String): String =
      val ended = if finalNewline then text + "\n" else text
      if crlf then ended.replace("\n", "\r\n") else ended

object TextFormat:

   def detect(original: String): TextFormat =
      val newlines = original.count(_ == '\n')
      val crlfs = original.sliding(2).count(_ == "\r\n")

      TextFormat(
         crlf         = crlfs * 2 > newlines,
         finalNewline = original.endsWith("\n"),
      )
