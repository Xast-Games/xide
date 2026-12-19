package org.xast.xide.ui.navigation

import java.nio.file.Path

import scala.collection.concurrent.TrieMap
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

import io.github.treesitter.jtreesitter.{InputEncoding, Language, Node, Parser, Point, Query, QueryCursor, Tree}

import org.xast.xide.core.diagnostic.{TextPosition, TextRange}
import org.xast.xide.core.log.Log
import org.xast.xide.plugin.{LanguageId, LanguageSupport, Module, Symbols}
import org.xast.xide.ui.syntax.SyntaxLanguage

final class SymbolTree private (
   val support: LanguageSupport,
   val symbols: Symbols,
   val language: Language,
   definitionQuery: Query,
   localQuery: Query,
):

   private val modules = TrieMap.empty[Path, Option[Module]]

   def parse[A](parser: Parser, text: String)(use: Tree => A): Option[A] =
      parser.parse(text, InputEncoding.UTF_16LE).toScala.map(tree => Using.resource(tree)(use))

   def definitions(tree: Tree, text: String, file: Path, library: Boolean): Vector[Definition] =
      val found = Using.resource(QueryCursor(definitionQuery)): cursor =>
         cursor.findMatches(tree.getRootNode).iterator.asScala.flatMap: matched =>
            val captures = matched.captures.asScala.map(capture => capture.name -> capture.node).toMap

            for
               name <- captures.get("name")
               kind <- captures.keys.find(_.startsWith("definition.")).map(_.stripPrefix("definition."))
            yield Definition(
               name      = SymbolTree.textOf(name, text),
               file      = file,
               range     = SymbolTree.rangeOf(name),
               kind      = kind,
               container = captures.get("container").map(SymbolTree.textOf(_, text)),
               library   = library,
            )
         .toVector

      found
         .groupBy(definition => definition.range)
         .values
         .map(same => same.find(_.container.isDefined).getOrElse(same.head))
         .toVector
         .sortBy(definition => (definition.range.start.line, definition.range.start.column))

   def moduleOf(file: Path): Option[Module] =
      modules.getOrElseUpdate(file, try symbols.module(file) catch case NonFatal(_) => None)

   def fileDefinition(file: Path, library: Boolean): Option[Definition] =
      moduleOf(file).map: module =>
         val start = TextPosition(0, 0)
         Definition(module.name, file, TextRange(start, start), "file", module.path.init.lastOption, library)

   def scopeOf(definition: Definition): List[String] =
      moduleOf(definition.file).fold(Nil)(module => if definition.kind == "file" then module.path.init else module.path)

   def identifierAt(tree: Tree, text: String, at: TextPosition): Option[Identifier] =
      def nodeAt(column: Int): Option[Node] =
         val point = Point(at.line, column * 2)
         tree.getRootNode.getNamedDescendant(point, point).toScala.filter(_.getType.endsWith("identifier"))

      nodeAt(at.column).orElse(Option.when(at.column > 0)(at.column - 1).flatMap(nodeAt))
         .map(node => Identifier(SymbolTree.textOf(node, text), SymbolTree.rangeOf(node), node.getStartByte, SymbolTree.kindOf(node)))

   def silent(tree: Tree, identifier: Identifier): Boolean =
      Using.resource(QueryCursor(localQuery)): cursor =>
         cursor.findMatches(tree.getRootNode).iterator.asScala.exists: matched =>
            matched.captures.asScala.exists: capture =>
               capture.name == "silent" && SymbolTree.covers(capture.node, identifier)

   def localFor(tree: Tree, text: String, identifier: Identifier, file: Path): Option[Definition] =
      Using.resource(QueryCursor(localQuery)): cursor =>
         cursor.findMatches(tree.getRootNode).iterator.asScala
            .flatMap: matched =>
               val captures = matched.captures.asScala.map(capture => capture.name -> capture.node).toMap

               def visible(local: Node): Boolean =
                  local.getStartByte == identifier.start ||
                  captures.get("after").fold(local.getStartByte < identifier.start)(_.getEndByte <= identifier.start)

               for
                  scope <- captures.get("scope").toList
                  if SymbolTree.covers(scope, identifier)
                  local <- captures.get("local").toList ++ captures.get("pattern").toList.flatMap(pattern => SymbolTree.bindings(pattern, text))
                  if SymbolTree.kindOf(local) == identifier.kind
                  if SymbolTree.textOf(local, text) == identifier.name
                  if visible(local)
               yield local
            .maxByOption(_.getStartByte)
            .map(local => Definition(identifier.name, file, SymbolTree.rangeOf(local), "local", None, library = false))

object SymbolTree:

   private val loaded = mutable.Map.empty[LanguageId, Option[SymbolTree]]

   def of(support: LanguageSupport): Option[SymbolTree] =
      loaded.synchronized(loaded.getOrElseUpdate(support.id, load(support)))

   private def load(support: LanguageSupport): Option[SymbolTree] =
      for
         symbols  <- support.symbols
         syntax   <- SyntaxLanguage.of(support)
         queries  <- queries(support, syntax.language, symbols)
      yield SymbolTree(support, symbols, syntax.language, queries._1, queries._2)

   private def queries(support: LanguageSupport, language: Language, symbols: Symbols): Option[(Query, Query)] =
      try
         Some((Query(language, symbols.definitions), Query(language, symbols.locals)))
      catch
         case NonFatal(e) =>
            Log.error(s"Cannot load the ${support.name} symbol queries", e)
            None

   def textOf(node: Node, text: String): String =
      text.substring(node.getStartByte / 2, node.getEndByte / 2)

   private def kindOf(node: Node): String =
      if node.getType == "shorthand_field_identifier" then "identifier" else node.getType

   private def covers(node: Node, identifier: Identifier): Boolean =
      node.getStartByte <= identifier.start && identifier.start < node.getEndByte

   private def bindings(pattern: Node, text: String): List[Node] =
      if pattern.getType.endsWith("identifier") then
         List(pattern).filterNot(node => textOf(node, text).headOption.exists(_.isUpper))
      else
         pattern.getNamedChildren.asScala.toList.zipWithIndex.flatMap: (child, i) =>
            if pattern.getFieldNameForNamedChild(i) == "type" then Nil else bindings(child, text)

   def rangeOf(node: Node): TextRange =
      TextRange(pointToPosition(node.getStartPoint), pointToPosition(node.getEndPoint))

   private def pointToPosition(point: Point): TextPosition =
      TextPosition(point.row, point.column / 2)

final case class Definition(
   name: String,
   file: Path,
   range: TextRange,
   kind: String,
   container: Option[String],
   library: Boolean,
)

final case class Identifier(name: String, range: TextRange, start: Int, kind: String)
