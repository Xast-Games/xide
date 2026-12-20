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
      var newlines = 0
      var crlfs = 0
      var index = original.indexOf('\n')

      while index >= 0 do
         newlines += 1
         if index > 0 && original.charAt(index - 1) == '\r' then crlfs += 1
         index = original.indexOf('\n', index + 1)

      TextFormat(
         crlf         = crlfs * 2 > newlines,
         finalNewline = original.endsWith("\n"),
      )
