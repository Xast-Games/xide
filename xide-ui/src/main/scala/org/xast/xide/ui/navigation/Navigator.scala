package org.xast.xide.ui.navigation

import java.nio.file.Path
import java.util.concurrent.{CompletableFuture, ExecutorService, Executors}

import scala.collection.mutable
import scala.util.Using
import scala.util.control.NonFatal

import io.github.treesitter.jtreesitter.Parser

import org.xast.xide.core.Workspace
import org.xast.xide.core.diagnostic.{TextPosition, TextRange}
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
         val result = CompletableFuture[Found]()

         Navigator.requests.execute: () =>
            if !result.isDone then
               try
                  discard(Navigator.resolve(Navigator.here(tree, normal, text, at), index).whenComplete: (found, error) =>
                     if error == null then discard(result.complete(found)) else discard(result.completeExceptionally(error))
                  )
               catch case NonFatal(e) => discard(result.completeExceptionally(e))

         result

   def complete(file: Path, text: String, at: TextPosition): Option[CompletableFuture[Completions]] =
      val normal = Workspace.normalize(file)

      treeFor(normal).map: tree =>
         val index = indexFor(normal)
         val ready = index.fold(CompletableFuture.completedFuture(()))(_.project.exceptionally(_ => ()))

         ready.thenApplyAsync(_ => Completer(tree, index, normal).complete(text, at), Navigator.requests)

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
               val own = tree.definitions(parsed, text, file, library = false)
               val sameFile = own.filter(_.name == identifier.name)

               Here(
                  tree       = tree,
                  file       = file,
                  text       = text,
                  own        = own,
                  identifier = identifier,
                  exact      = tree.localFor(parsed, text, identifier, file).orElse(sameFile.find(_.range == identifier.range)),
                  sameFile   = sameFile,
                  hints      = tree.symbols.hints(text, identifier.name, identifier.range.start),
                  scope      = tree.symbols.scope(text, identifier.name, identifier.range.start, tree.moduleOf(file).fold(Nil)(_.path)),
                  bare       = bare(text, identifier.start / 2),
                  expected   = tree.symbols.expected(text, identifier.range.start),
               )
         .flatten

   def resolve(here: Option[Here], index: Option[SymbolIndex]): CompletableFuture[Found] = here match
      case None =>
         CompletableFuture.completedFuture(Found(None, Vector.empty))

      case Some(here) if here.exact.isDefined =>
         CompletableFuture.completedFuture(Found(Some(here.identifier.name), here.exact.toVector, Some(here.identifier.range)))

      case Some(here) =>
         index match
            case None =>
               CompletableFuture.completedFuture(here.found(Vector.empty))

            case Some(index) =>
               index.project.thenCompose: _ =>
                  val typed = here.typed(index)
                  val first = typed.found(index.lookup(here.identifier.name, here.file))

                  if Ranking.settled(typed, first.definitions) then CompletableFuture.completedFuture(first)
                  else index.libraries.thenApply(_ => here.typed(index).found(index.lookup(here.identifier.name, here.file)))

   private def bare(text: String, offset: Int): Boolean =
      val before = text.substring(0, offset).reverse.dropWhile(_.isWhitespace)
      if before.startsWith(".") then false
      else if before.startsWith("::") then
         !before.drop(2).dropWhile(_.isWhitespace).takeWhile(char => Character.isJavaIdentifierPart(char) || char == '>').lastOption.exists(char => char.isUpper || char == '>')
      else true

   private def daemon(name: String): java.util.concurrent.ThreadFactory =
      runnable =>
         val thread = Thread(runnable, name)
         thread.setDaemon(true)
         thread

final case class Found(name: Option[String], definitions: Vector[Definition], range: Option[TextRange] = None)

final case class Here(
   tree: SymbolTree,
   file: Path,
   text: String,
   own: Vector[Definition],
   identifier: Identifier,
   exact: Option[Definition],
   sameFile: Vector[Definition],
   hints: List[String],
   scope: List[String],
   bare: Boolean = false,
   expected: Option[String] = None,
   receiver: Option[String] = None,
   origin: List[String] = Nil,
):

   def typed(index: SymbolIndex): Here =
      val found =
         try tree.symbols.receiver(text, identifier.range.start, index.declarations(own, file))
         catch case NonFatal(e) =>
            Log.warn(s"Cannot infer the type before `${identifier.name}` in `$file`: $e")
            None

      val module = tree.moduleOf(file).fold(Nil)(_.path)
      copy(receiver = found, origin = found.fold(Nil)(name => tree.symbols.origin(text, name, module)))

   def found(elsewhere: Vector[Definition]): Found =
      Found(Some(identifier.name), Ranking.best(this, sameFile ++ elsewhere), Some(identifier.range))

object Ranking:

   def best(here: Here, candidates: Vector[Definition]): Vector[Definition] =
      val scored = candidates.distinct.filter(definition => here.expected.forall(_ == definition.kind)).map(definition => definition -> score(here, definition))

      scored.map(_._2).maxOption.fold(Vector.empty): top =>
         scored
            .collect { case (definition, score) if score == top => definition }
            .sortBy(definition => (definition.library, definition.file.toString, definition.range.start.line))

   def settled(here: Here, best: Vector[Definition]): Boolean =
      best.nonEmpty && (here.hints.isEmpty && here.scope.isEmpty && here.receiver.isEmpty || best.exists(definition => matches(here, definition) > 0))

   private def score(here: Here, definition: Definition): Int =
      val container = if definition.container.exists(here.hints.contains) then 8 else 0
      val sameFile = if definition.file == here.file then 4 else 0
      val project = if definition.library then 0 else 1
      val reachable = if here.tree.reachable(definition, here.file) then 1 else 0
      val standalone = if here.bare && here.receiver.isEmpty && (definition.container.isEmpty || definition.kind == "variant") then 1 else 0
      val native = if here.tree.native(definition) then 1 else 0
      val misplaced = if here.expected.isEmpty && definition.kind == "macro" then 1 else 0

      64 * received(here, definition) + 16 * scoped(here, definition) + 8 * origin(here, definition) + container + sameFile + 2 * paths(here, definition) + project + reachable + standalone + native - misplaced

   private def matches(here: Here, definition: Definition): Int =
      received(here, definition) + scoped(here, definition) + (if definition.container.exists(here.hints.contains) then 1 else 0) + paths(here, definition)

   private def received(here: Here, definition: Definition): Int =
      if here.receiver.isDefined && definition.container == here.receiver then 1 else 0

   private def origin(here: Here, definition: Definition): Int =
      if here.origin.nonEmpty && here.tree.moduleOf(definition.file).flatMap(_.path.headOption) == here.origin.headOption then 1 else 0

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
