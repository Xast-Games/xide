package org.xast.xide.ui.syntax

import java.awt.Color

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
