package org.xast.xide.ui.editor

object Typing:

   val pairs: Map[Char, Char] = Map('(' -> ')', '[' -> ']', '{' -> '}', '"' -> '"')
   val closers: Set[Char] = Set(')', ']', '}')

   private val sampled = 2000
   private val scanned = 5000
   private val defaultUnit = "    "

   def indentUnit(lines: Iterable[String]): String =
      val indented = lines.iterator.map(leading).filter(_.nonEmpty).take(sampled).toVector

      if indented.isEmpty then defaultUnit
      else if indented.count(_.startsWith("\t")) * 2 > indented.size then "\t"
      else
         val widths = indented.filterNot(_.contains('\t')).map(_.length)
         def share(step: Int) = widths.count(_ % step == 0).toDouble / Math.max(1, widths.size)

         if share(4) >= 0.8 then defaultUnit
         else if share(2) >= 0.8 then "  "
         else defaultUnit

   def leading(line: String): String =
      line.takeWhile(char => char == ' ' || char == '\t')

   def tabStop(column: Int, unit: String): String =
      if unit == "\t" then "\t" else " " * (unit.length - column % unit.length)

   def outdent(line: String, unit: String): Int =
      if line.startsWith("\t") then 1
      else Math.min(line.takeWhile(_ == ' ').length, if unit == "\t" then defaultUnit.length else unit.length)

   def wordRange(line: String, column: Int): (Int, Int) =
      if line.isEmpty then (0, 0)
      else
         val at = Math.min(column, line.length - 1)
         val kind = kindOf(line(at))
         val start = Iterator.iterate(at)(_ - 1).takeWhile(i => i >= 0 && kindOf(line(i)) == kind).toSeq.last
         val end = Iterator.iterate(at)(_ + 1).takeWhile(i => i < line.length && kindOf(line(i)) == kind).toSeq.last + 1
         (start, end)

   def wordLeft(line: String, column: Int): Int =
      val spaces = Iterator.iterate(column)(_ - 1).takeWhile(i => i > 0 && line(i - 1).isWhitespace).toSeq.lastOption.fold(column)(_ - 1)
      val start = Math.min(spaces, column)

      if start == 0 then 0
      else
         val kind = kindOf(line(start - 1))
         Iterator.iterate(start)(_ - 1).takeWhile(i => i > 0 && kindOf(line(i - 1)) == kind).toSeq.last - 1

   def wordRight(line: String, column: Int): Int =
      val start = Iterator.iterate(column)(_ + 1).find(i => i >= line.length || !line(i).isWhitespace).get

      if start >= line.length then line.length
      else
         val kind = kindOf(line(start))
         Iterator.iterate(start)(_ + 1).find(i => i >= line.length || kindOf(line(i)) != kind).get

   def openingIndent(lines: scala.collection.IndexedSeq[String], line: Int, column: Int): Option[String] =
      var depth = 0
      var found: Option[String] = None
      var row = line

      while found.isEmpty && row >= 0 && line - row < scanned do
         val text = lines(row)
         var at = (if row == line then column else text.length) - 1

         while found.isEmpty && at >= 0 do
            text(at) match
               case '}' => depth += 1
               case '{' if depth == 0 => found = Some(leading(text))
               case '{' => depth -= 1
               case _ => ()
            at -= 1

         row -= 1

      found

   def opensBlock(before: String): Boolean =
      before.reverseIterator.find(!_.isWhitespace).exists(char => char == '{' || char == '(' || char == '[')

   def insideString(before: String): Boolean =
      before.foldLeft((false, false)) { case ((inside, escaped), char) =>
         if escaped then (inside, false)
         else if char == '\\' then (inside, inside)
         else if char == '"' then (!inside, false)
         else (inside, false)
      }._1

   def closesAfter(next: Option[Char]): Boolean =
      next.forall(char => char.isWhitespace || closers(char) || char == ';' || char == ',' || char == '.')

   private def kindOf(char: Char): Int =
      if Character.isJavaIdentifierPart(char) then 0
      else if char.isWhitespace then 1
      else 2
