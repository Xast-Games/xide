package org.xast.xide.search_plugin

import java.io.IOException
import java.nio.file.{Files, Path}
import java.util.regex.Pattern

import scala.jdk.CollectionConverters.*

import org.xast.xide.core.file.TextFile

final case class LineMatch(line: Int, column: Int, preview: String, from: Int, until: Int)

final case class FileMatches(file: Path, matches: Vector[LineMatch])

object Searcher:

   val maxMatches: Int = 20000
   private val maxFileSize: Long = 10L * 1024 * 1024
   private val context = 40
   private val previewLength = 240
   private val batchSize = 64

   def run(
      root: Path,
      files: Vector[Path],
      pattern: Pattern,
      filter: FileFilter,
      open: Map[Path, String],
      cancelled: () => Boolean,
      found: FileMatches => Unit,
   ): Boolean =
      var count = 0
      val anywhere = Pattern.compile(pattern.pattern, pattern.flags | Pattern.MULTILINE)

      def scan(file: Path): Vector[LineMatch] =
         if cancelled() then Vector.empty
         else
            open.get(file).orElse(read(file)).fold(Vector.empty): content =>
               if anywhere.matcher(content).find() then matchesIn(content, pattern) else Vector.empty

      files.iterator
         .filter(file => filter.accepts(root.relativize(file).toString))
         .grouped(batchSize)
         .takeWhile(_ => !cancelled() && count < maxMatches)
         .foreach: batch =>
            val scanned = batch.asJava.parallelStream()
               .map(scan)
               .toList
               .asScala

            batch.zip(scanned).foreach: (file, all) =>
               val matches = all.take(maxMatches - count)

               if matches.nonEmpty then
                  count += matches.size
                  found(FileMatches(file, matches))

      count >= maxMatches

   def matchesIn(content: String, pattern: Pattern): Vector[LineMatch] =
      val matches = Vector.newBuilder[LineMatch]

      content.split("\n", -1).iterator.zipWithIndex.foreach: (line, index) =>
         val matcher = pattern.matcher(line)

         while matcher.find() do
            if matcher.end > matcher.start then
               matches += preview(index, line, matcher.start, matcher.end)

      matches.result()

   private def preview(index: Int, line: String, start: Int, end: Int): LineMatch =
      val indent = line.indexWhere(!_.isWhitespace).max(0).min(start)
      val from = if start - indent > context then start - context + 10 else indent
      val shownEnd = end.min(start + previewLength)
      val until = (from + previewLength).max(shownEnd).min(line.length)
      val cut = if from > indent then "…" else ""
      val text = cut + line.substring(from, until).replace('\t', ' ')

      LineMatch(index, start, text, start - from + cut.length, shownEnd - from + cut.length)

   private def read(file: Path): Option[String] =
      try
         Option.when(Files.size(file) <= maxFileSize && !TextFile.isBinary(file))(file)
            .flatMap(TextFile.read(_).toOption)
            .map(_._1)
      catch
         case _: IOException => None
