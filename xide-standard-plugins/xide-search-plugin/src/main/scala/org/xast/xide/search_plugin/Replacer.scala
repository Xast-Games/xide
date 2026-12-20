package org.xast.xide.search_plugin

import java.util.regex.Pattern

import org.xast.xide.core.diagnostic.{TextPosition, TextRange}
import org.xast.xide.plugin.TextEdit

object Replacer:

   def edits(content: String, pattern: Pattern, replacement: String, regex: Boolean): Vector[TextEdit] =
      val edits = Vector.newBuilder[TextEdit]

      content.split("\n", -1).iterator.zipWithIndex.foreach: (line, index) =>
         val matcher = pattern.matcher(line)
         var appended = 0

         while matcher.find() do
            if matcher.end > matcher.start then
               val text =
                  if regex then
                     val out = java.lang.StringBuilder()
                     matcher.appendReplacement(out, replacement)
                     out.substring(matcher.start - appended)
                  else
                     replacement

               appended = matcher.end
               edits += TextEdit(TextRange(TextPosition(index, matcher.start), TextPosition(index, matcher.end)), text)

      edits.result()

   def apply(content: String, edits: Vector[TextEdit]): String =
      val lines = content.split("\n", -1)

      edits.groupBy(_.range.start.line).foreach: (index, onLine) =>
         lines(index) = onLine.sortBy(_.range.start.column).reverse.foldLeft(lines(index)): (line, edit) =>
            line.patch(edit.range.start.column, edit.text, edit.range.end.column - edit.range.start.column)

      lines.mkString("\n")
