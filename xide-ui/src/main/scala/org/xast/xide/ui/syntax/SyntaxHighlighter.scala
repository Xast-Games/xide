package org.xast.xide.ui.syntax

import java.awt.Color

import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*
import scala.util.Using

import io.github.treesitter.jtreesitter.{InputEdit, InputEncoding, Parser, Point, QueryCursor, Tree}

final class SyntaxHighlighter(language: SyntaxLanguage, theme: SyntaxTheme) extends AutoCloseable:

   private val parser: Parser = new Parser(language.language)
   private val cache = mutable.Map.empty[Int, Vector[Highlight]]
   private var tree: Option[Tree] = None
   private var text: String = ""
   private var lines: Lines = Lines.of("")

   private val colors: Map[String, Option[Color]] =
      language.highlights.getCaptureNames.asScala.map(name => name -> theme.color(name)).toMap

   def reparse(next: String): Unit =
      val nextLines = Lines.of(next)
      val change = Change.between(text, next)

      if tree.isEmpty || change.nonEmpty then
         change.foreach(change => tree.foreach(_.edit(change.toEdit(lines, nextLines))))
         val parsed = parser.parse(next, InputEncoding.UTF_16LE, tree.orNull).toScala
         tree.foreach(_.close())
         tree = parsed
         text = next
         lines = nextLines
         cache.clear()

   def highlights(from: Int, until: Int): Int => Vector[Highlight] =
      val missing = (from until Math.min(until, lines.count)).filterNot(cache.contains)

      if missing.nonEmpty then
         val first = missing.head
         val last = missing.last + 1
         cache ++= Highlight.lines(captures(first, last), lines, first, last)

      line => cache.getOrElse(line, Vector.empty)

   override def close(): Unit =
      tree.foreach(_.close())
      tree = None
      parser.close()

   private def captures(from: Int, until: Int): Vector[Capture] =
      tree.fold(Vector.empty): tree =>
         Using.resource(new QueryCursor(language.highlights)): cursor =>
            cursor.setPointRange(new Point(from, 0), new Point(until, 0))
            cursor.findCaptures(tree.getRootNode).iterator.asScala.map: entry =>
               val matched = entry.getValue
               val capture = matched.captures.get(entry.getKey)
               val node = capture.node

               Capture(
                  start   = node.getStartByte / 2,
                  end     = node.getEndByte / 2,
                  pattern = matched.patternIndex,
                  color   = colors.getOrElse(capture.name, None),
               )
            .toVector

final case class Highlight(from: Int, until: Int, color: Color)

object Highlight:

   def lines(captures: Seq[Capture], lines: Lines, from: Int, until: Int): Map[Int, Vector[Highlight]] =
      val base = lines.start(from)
      val limit = lines.end(until - 1)
      val colors = new Array[Color](limit - base)

      captures.sortBy(capture => (capture.start - capture.end, -capture.pattern)).foreach: capture =>
         val color = capture.color.orNull
         var i = Math.max(capture.start, base)
         val stop = Math.min(capture.end, limit)

         while i < stop do
            colors(i - base) = color
            i += 1

      (from until until).map(line => line -> runs(colors, lines.start(line) - base, lines.end(line) - base)).toMap

   private def runs(colors: Array[Color], start: Int, end: Int): Vector[Highlight] =
      val result = Vector.newBuilder[Highlight]
      var i = start

      while i < end do
         val color = colors(i)
         var j = i + 1

         while j < end && (colors(j) eq color) do
            j += 1

         if color != null then
            result += Highlight(i - start, j - start, color)

         i = j

      result.result()

final case class Capture(start: Int, end: Int, pattern: Int, color: Option[Color])

final case class Change(start: Int, oldEnd: Int, newEnd: Int):

   def toEdit(before: Lines, after: Lines): InputEdit =
      InputEdit(start * 2, oldEnd * 2, newEnd * 2, before.point(start), before.point(oldEnd), after.point(newEnd))

object Change:

   def between(before: String, after: String): Option[Change] =
      val shorter = Math.min(before.length, after.length)
      var prefix = 0

      while prefix < shorter && before.charAt(prefix) == after.charAt(prefix) do
         prefix += 1

      var suffix = 0

      while suffix < shorter - prefix && before.charAt(before.length - 1 - suffix) == after.charAt(after.length - 1 - suffix) do
         suffix += 1

      if prefix == before.length && prefix == after.length then
         None
      else
         Some(Change(prefix, before.length - suffix, after.length - suffix))

final class Lines private (starts: Array[Int], length: Int):

   def count: Int = starts.length

   def start(line: Int): Int = starts(line)

   def end(line: Int): Int =
      if line + 1 < count then starts(line + 1) - 1 else length

   def point(offset: Int): Point =
      val found = java.util.Arrays.binarySearch(starts, offset)
      val line = if found >= 0 then found else -found - 2

      new Point(line, (offset - starts(line)) * 2)

object Lines:

   def of(text: String): Lines =
      val starts = Array.newBuilder[Int]
      starts += 0

      var i = text.indexOf('\n')
      while i >= 0 do
         starts += i + 1
         i = text.indexOf('\n', i + 1)

      new Lines(starts.result(), text.length)
