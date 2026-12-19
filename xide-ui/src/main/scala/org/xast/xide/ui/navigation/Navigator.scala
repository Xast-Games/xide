package org.xast.xide.ui.navigation

import java.nio.file.Path
import java.util.concurrent.{CompletableFuture, ExecutorService, Executors}

import scala.collection.mutable
import scala.util.Using
import scala.util.control.NonFatal

import io.github.treesitter.jtreesitter.Parser

import org.xast.xide.core.Workspace
import org.xast.xide.core.diagnostic.TextPosition
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.discard
import org.xast.xide.plugin.{LanguageId, LanguageSupport}

final class Navigator(languages: List[LanguageSupport]):

   private val indexes = mutable.Map.empty[(LanguageId, Path), SymbolIndex]

   def warm(file: Path): Unit =
      discard(indexFor(Workspace.normalize(file)))

   def saved(file: Path): Unit =
      val normal = Workspace.normalize(file)
      indexFor(normal).foreach(_.refresh(normal))

   def isLibrary(file: Path): Boolean = synchronized:
      indexes.values.exists(_.isLibrary(Workspace.normalize(file)))

   def status(file: Path): Option[String] = synchronized:
      val normal = Workspace.normalize(file)
      indexes.values.find(_.owns(normal)).flatMap(_.status)

   def find(file: Path, text: String, at: TextPosition): Option[CompletableFuture[Found]] =
      val normal = Workspace.normalize(file)

      treeFor(normal).map: tree =>
         val index = indexFor(normal)

         CompletableFuture
            .supplyAsync(() => Navigator.here(tree, normal, text, at), Navigator.requests)
            .thenCompose(here => Navigator.resolve(here, index))

   private def treeFor(file: Path): Option[SymbolTree] =
      languages.find(support => claims(support, file)).flatMap(SymbolTree.of)

   private def indexFor(file: Path): Option[SymbolIndex] = synchronized:
      treeFor(file).flatMap: tree =>
         indexes.collectFirst { case ((id, _), index) if id == tree.support.id && index.owns(file) => index }
            .orElse(rootOf(tree, file).map(root => indexes.getOrElseUpdate((tree.support.id, root), SymbolIndex(root, tree, Navigator.workers, SymbolCache.of(tree)))))

   private def rootOf(tree: SymbolTree, file: Path): Option[Path] =
      try
         tree.symbols.root(file).map(Workspace.normalize)
      catch
         case NonFatal(e) =>
            Log.error(s"Cannot find the project of `$file`", e)
            None

   private def claims(support: LanguageSupport, file: Path): Boolean =
      try support.claims(file)
      catch case NonFatal(_) => false

object Navigator:

   private val workers: ExecutorService =
      Executors.newFixedThreadPool(Math.max(1, Runtime.getRuntime.availableProcessors - 1), daemon("xide-symbols"))

   private val requests: ExecutorService =
      Executors.newSingleThreadExecutor(daemon("xide-navigation"))

   def here(tree: SymbolTree, file: Path, text: String, at: TextPosition): Option[Here] =
      Using.resource(Parser(tree.language)): parser =>
         tree.parse(parser, text): parsed =>
            tree.identifierAt(parsed, text, at).filterNot(tree.silent(parsed, _)).map: identifier =>
               val sameFile = tree.definitions(parsed, text, file, library = false).filter(_.name == identifier.name)

               Here(
                  tree       = tree,
                  file       = file,
                  identifier = identifier,
                  exact      = tree.localFor(parsed, text, identifier, file).orElse(sameFile.find(_.range == identifier.range)),
                  sameFile   = sameFile,
                  hints      = tree.symbols.hints(text, identifier.name, identifier.range.start),
                  scope      = tree.symbols.scope(text, identifier.name, identifier.range.start, tree.moduleOf(file).fold(Nil)(_.path)),
               )
         .flatten

   def resolve(here: Option[Here], index: Option[SymbolIndex]): CompletableFuture[Found] = here match
      case None =>
         CompletableFuture.completedFuture(Found(None, Vector.empty))

      case Some(here) if here.exact.isDefined =>
         CompletableFuture.completedFuture(Found(Some(here.identifier.name), here.exact.toVector))

      case Some(here) =>
         index match
            case None =>
               CompletableFuture.completedFuture(here.found(Vector.empty))

            case Some(index) =>
               index.project.thenCompose: _ =>
                  val first = here.found(index.lookup(here.identifier.name, here.file))

                  if Ranking.settled(here, first.definitions) then CompletableFuture.completedFuture(first)
                  else index.libraries.thenApply(_ => here.found(index.lookup(here.identifier.name, here.file)))

   private def daemon(name: String): java.util.concurrent.ThreadFactory =
      runnable =>
         val thread = Thread(runnable, name)
         thread.setDaemon(true)
         thread

final case class Found(name: Option[String], definitions: Vector[Definition])

final case class Here(
   tree: SymbolTree,
   file: Path,
   identifier: Identifier,
   exact: Option[Definition],
   sameFile: Vector[Definition],
   hints: List[String],
   scope: List[String],
):

   def found(elsewhere: Vector[Definition]): Found =
      Found(Some(identifier.name), Ranking.best(this, sameFile ++ elsewhere))

object Ranking:

   def best(here: Here, candidates: Vector[Definition]): Vector[Definition] =
      val scored = candidates.distinct.map(definition => definition -> score(here, definition))

      scored.map(_._2).maxOption.fold(Vector.empty): top =>
         scored
            .collect { case (definition, score) if score == top => definition }
            .sortBy(definition => (definition.library, definition.file.toString, definition.range.start.line))

   def settled(here: Here, best: Vector[Definition]): Boolean =
      best.nonEmpty && (here.hints.isEmpty && here.scope.isEmpty || best.exists(definition => matches(here, definition) > 0))

   private def score(here: Here, definition: Definition): Int =
      val container = if definition.container.exists(here.hints.contains) then 8 else 0
      val sameFile = if definition.file == here.file then 4 else 0
      val project = if definition.library then 0 else 1

      16 * scoped(here, definition) + container + sameFile + 2 * paths(here, definition) + project

   private def matches(here: Here, definition: Definition): Int =
      scoped(here, definition) + (if definition.container.exists(here.hints.contains) then 1 else 0) + paths(here, definition)

   private def scoped(here: Here, definition: Definition): Int =
      if here.scope.isEmpty then 0
      else
         val scope = here.tree.scopeOf(definition)
         if scope == here.scope then 2 else if scope.startsWith(here.scope) then 1 else 0

   private def paths(here: Here, definition: Definition): Int =
      val parts = (0 until definition.file.getNameCount).map(i => part(definition.file.getName(i).toString)).toSet
      here.hints.distinct.count(hint => parts.contains(part(hint)))

   private def part(name: String): String =
      name.replaceFirst("""\.[^.]*$""", "").replaceFirst("""-\d[\w.+-]*$""", "").replace('-', '_')
