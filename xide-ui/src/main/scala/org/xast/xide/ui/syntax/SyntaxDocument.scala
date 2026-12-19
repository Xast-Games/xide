package org.xast.xide.ui.syntax

import java.awt.Color
import java.util.concurrent.{ExecutorService, Executors}
import java.util.concurrent.atomic.AtomicReference
import javax.swing.SwingUtilities

import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

import io.github.treesitter.jtreesitter.{InputEncoding, Node, Parser, Point, QueryCursor, Tree}

import org.xast.xide.core.diagnostic.{Diagnostic, Severity, TextPosition, TextRange}
import org.xast.xide.core.log.Log

final class SyntaxDocument(language: SyntaxLanguage, theme: SyntaxTheme) extends AutoCloseable:

   private val parsing = Parsing(language)
   private val pending = AtomicReference[String](null)
   private val cache = mutable.Map.empty[Int, Vector[Highlight]]
   private var tree: Option[Tree] = None
   private var lines: Lines = Lines.of("")
   private var errors: Vector[Diagnostic] = Vector.empty
   private var listener: () => Unit = () => ()
   private var closed = false

   private val colors: Map[String, Option[Color]] =
      language.highlights.getCaptureNames.asScala.map(name => name -> theme.color(name)).toMap

   def onChange(listener: () => Unit): Unit =
      this.listener = listener

   def update(text: String): Unit =
      if pending.getAndSet(text) == null then
         SyntaxDocument.worker.execute(() => parsePending())

   def diagnostics: Vector[Diagnostic] = errors

   def highlights(from: Int, until: Int): Int => Vector[Highlight] =
      val missing = (from until Math.min(until, lines.count)).filterNot(cache.contains)

      if missing.nonEmpty then
         val first = missing.head
         val last = missing.last + 1
         cache ++= Highlight.lines(tree.fold(Vector.empty)(captures(_, first, last)), lines, first, last)

      line => cache.getOrElse(line, Vector.empty)

   override def close(): Unit =
      closed = true
      tree.foreach(_.close())
      tree = None
      SyntaxDocument.worker.execute(() => parsing.close())

   private def parsePending(): Unit =
      val text = pending.getAndSet(null)

      if text != null then
         try
            parsing.parse(text).foreach(parsed => SwingUtilities.invokeLater(() => show(parsed)))
         catch
            case NonFatal(e) => Log.error(s"Cannot parse ${language.support.name}", e)

   private def show(parsed: Parsed): Unit =
      if closed then
         parsed.tree.close()
      else
         tree.foreach(_.close())
         tree = Some(parsed.tree)
         lines = parsed.lines
         errors = parsed.errors
         cache.clear()
         listener()

   private def captures(tree: Tree, from: Int, until: Int): Vector[Capture] =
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

object SyntaxDocument:

   private val worker: ExecutorService = Executors.newSingleThreadExecutor: task =>
      val thread = Thread(task, "xide-syntax")
      thread.setDaemon(true)
      thread

final class Parsing(language: SyntaxLanguage) extends AutoCloseable:

   private val parser = new Parser(language.language)
   private var tree: Option[Tree] = None
   private var text = ""
   private var lines = Lines.of("")
   private var closed = false

   def parse(next: String): Option[Parsed] =
      val nextLines = Lines.of(next)
      val change = Change.between(text, next)

      if closed || tree.nonEmpty && change.isEmpty then
         None
      else
         change.foreach(change => tree.foreach(_.edit(change.toEdit(lines, nextLines))))
         val parsed = parser.parse(next, InputEncoding.UTF_16LE, tree.orNull).toScala
         tree.foreach(_.close())
         tree = parsed
         text = next
         lines = nextLines

         parsed.map(tree => Parsed(tree.clone(), nextLines, SyntaxErrors.of(tree.getRootNode)))

   override def close(): Unit =
      closed = true
      tree.foreach(_.close())
      tree = None
      parser.close()

final case class Parsed(tree: Tree, lines: Lines, errors: Vector[Diagnostic])

object SyntaxErrors:

   private val limit: Int = 100
   private val shown: Int = 30

   def of(root: Node): Vector[Diagnostic] =
      val found = Vector.newBuilder[Diagnostic]
      var count = 0

      def visit(node: Node): Unit =
         if count < limit then
            if node.isMissing then
               found += diagnostic(node, s"Missing `${node.getType}`")
               count += 1
            else if node.isError then
               found += firstLine(diagnostic(node, unexpected(node)), node)
               count += 1
            else if node.hasError then
               node.getChildren.asScala.foreach(visit)

      visit(root)
      found.result()

   private def diagnostic(node: Node, message: String): Diagnostic =
      Diagnostic(TextRange(position(node.getStartPoint), position(node.getEndPoint)), Severity.Error, message)

   private def firstLine(error: Diagnostic, node: Node): Diagnostic =
      val range = error.range

      if range.start.line == range.end.line then
         error
      else
         val length = Option(node.getText).map(_.takeWhile(_ != '\n').length).getOrElse(0)
         error.copy(range = range.copy(end = TextPosition(range.start.line, range.start.column + length)))

   private def position(point: Point): TextPosition =
      TextPosition(point.row, point.column / 2)

   private def unexpected(node: Node): String =
      Option(node.getText).map(_.linesIterator.nextOption.getOrElse("").trim).filter(_.nonEmpty) match
         case Some(text) if text.length > shown => s"Syntax error, unexpected `${text.take(shown)}…`"
         case Some(text)                        => s"Syntax error, unexpected `$text`"
         case None                              => "Syntax error"
