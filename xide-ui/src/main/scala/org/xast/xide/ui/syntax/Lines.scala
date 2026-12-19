package org.xast.xide.ui.syntax

import io.github.treesitter.jtreesitter.{InputEdit, Point}

final class Lines private (starts: Array[Int], length: Int):

   def count: Int = starts.length

   def start(line: Int): Int = starts(line)

   def end(line: Int): Int =
      if line + 1 < count then starts(line + 1) - 1 else length

   def line(offset: Int): Int =
      val found = java.util.Arrays.binarySearch(starts, offset)
      if found >= 0 then found else -found - 2

   def offset(line: Int, column: Int): Int =
      if line >= count then length
      else Math.min(start(line) + Math.max(column, 0), end(line))

   def point(offset: Int): Point =
      val line = this.line(offset)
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

final case class Change(start: Int, oldEnd: Int, newEnd: Int):

   def shift(offset: Int): Int =
      if offset < start then offset
      else if offset >= oldEnd then offset + newEnd - oldEnd
      else start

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
