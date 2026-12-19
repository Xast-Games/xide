package org.xast.xide.ui.navigation

import java.io.IOException
import java.lang.foreign.{FunctionDescriptor, Linker, ValueLayout}
import java.lang.management.{ManagementFactory, MemoryType}
import java.nio.file.{FileVisitResult, Files, Path, SimpleFileVisitor}
import java.nio.file.attribute.BasicFileAttributes
import java.util.concurrent.{CompletableFuture, ExecutorService}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}

import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

import io.github.treesitter.jtreesitter.Parser

import org.xast.xide.core.Workspace
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.discard
import org.xast.xide.plugin.{Declaration, Declarations}

final class SymbolIndex(val root: Path, tree: SymbolTree, workers: ExecutorService, cache: SymbolCache):

   private val names = mutable.HashMap.empty[String, Vector[Definition]]
   private val files = mutable.HashMap.empty[Path, Vector[Definition]]
   private val owned = mutable.HashMap.empty[String, Vector[Definition]]
   private val done = AtomicInteger()
   private val total = AtomicInteger()
   private val cached = AtomicInteger()
   private val starved = AtomicBoolean()
   private val began = System.nanoTime()
   @volatile private var stage: Option[String] = Some("project")
   @volatile private var libraryRoots: List[Path] = Nil

   val project: CompletableFuture[Unit] =
      CompletableFuture
         .supplyAsync(() => SymbolIndex.sources(root, tree, library = false), workers)
         .thenCompose: sources =>
            total.addAndGet(sources.files.size)
            parse(sources.files, library = false)
         .thenApply: found =>
            Log.info(f"Indexed ${found.size} ${tree.support.name} files of `$root` in ${seconds}%.1f s")

   val libraries: CompletableFuture[Unit] =
      project
         .thenApplyAsync(
            _ =>
               done.set(0)
               total.set(0)
               stage = Some("libraries")
               libraryRootsOf()
            ,
            workers,
         )
         .thenCompose: roots =>
            libraryRoots = roots
            CompletableFuture.allOf(roots.map(library)*)
         .handle: (_, error) =>
            stage = None
            Option(error).foreach(e => Log.error(s"Cannot index the libraries of `$root`", e))

            Log.info(
               f"Indexed ${libraryRoots.size} ${tree.support.name} libraries of `$root`, ${total.get} files " +
               f"(${cached.get} libraries from the cache) in ${seconds}%.1f s"
            )

            Memory.trim()

   def status: Option[String] =
      stage.map: stage =>
         if total.get == 0 then s"Indexing ${tree.support.name} $stage…"
         else s"Indexing ${tree.support.name} $stage: ${done.get} / ${total.get} files"

   def lookup(name: String, except: Path): Vector[Definition] = synchronized:
      names.getOrElse(name, Vector.empty).filterNot(_.file == except)

   def members(owner: String, except: Path): Vector[Definition] = synchronized:
      owned.getOrElse(owner, Vector.empty).filterNot(_.file == except)

   def namesWhere(accept: String => Boolean): Vector[String] = synchronized:
      names.keysIterator.filter(accept).toVector

   def inside(module: List[String], except: Path, deep: Boolean): Vector[(Definition, Boolean)] =
      val all = synchronized(files.toVector)
      val top = (definition: Definition) => definition.container.isEmpty && definition.kind != "file"

      all.filterNot(_._1 == except).flatMap: (file, found) =>
         tree.moduleOf(file).map(_.path) match
            case Some(path) if path == module => found.filter(top).map(_ -> true)
            case Some(path) if path.nonEmpty && path.init == module => found.filter(definition => definition.kind == "file" || deep && top(definition)).map(definition => definition -> (definition.kind == "file"))
            case _ => Vector.empty

   def declarations(own: Vector[Definition], file: Path): Declarations =
      (name, container) =>
         (own.iterator ++ lookup(name, file).sortBy(_.library).iterator)
            .filter(definition => definition.name == name && definition.container == container)
            .map(definition => Declaration(definition.name, definition.kind, definition.container, definition.signature, definition.library))
            .toList

   def owns(file: Path): Boolean =
      file.startsWith(root) || libraryRoots.exists(file.startsWith)

   def isLibrary(file: Path): Boolean =
      libraryRoots.exists(file.startsWith)

   def refresh(file: Path): Unit =
      if tree.support.claims(file) then
         discard(CompletableFuture.runAsync(() => Using.resource(Parser(tree.language))(parser => put(file, read(parser, file, isLibrary(file)))), workers))

   private def seconds: Double =
      (System.nanoTime() - began) / 1e9

   private def libraryRootsOf(): List[Path] =
      try
         val all = tree.symbols.libraries(root).map(Workspace.normalize).filterNot(_.startsWith(root)).distinct.sortBy(_.getNameCount)
         all.foldLeft(List.empty[Path])((kept, dir) => if kept.exists(dir.startsWith) then kept else dir :: kept).reverse
      catch
         case NonFatal(e) =>
            Log.error(s"Cannot find the libraries of `$root`", e)
            Nil

   private def library(dir: Path): CompletableFuture[Unit] =
      CompletableFuture
         .supplyAsync(() => SymbolIndex.sources(dir, tree, library = true), workers)
         .thenCompose: sources =>
            total.addAndGet(sources.files.size)

            if hungry() then CompletableFuture.completedFuture(())
            else
               cache.load(dir, sources.fingerprint) match
                  case Some(found) =>
                     found.foreach(put)
                     done.addAndGet(sources.files.size)
                     cached.incrementAndGet()
                     CompletableFuture.completedFuture(())

                  case None =>
                     parse(sources.files, library = true).thenApply: found =>
                        if found.size == sources.files.size then cache.save(dir, sources.fingerprint, found)
         .thenApply(_ => ())

   private def parse(sources: Vector[Path], library: Boolean): CompletableFuture[Vector[(Path, Vector[Definition])]] =
      val chunks = sources.grouped(SymbolIndex.chunk).toVector.map: chunk =>
         CompletableFuture.supplyAsync(
            () =>
               Using.resource(Parser(tree.language)): parser =>
                  val found = Vector.newBuilder[(Path, Vector[Definition])]

                  try
                     chunk.iterator.takeWhile(_ => !hungry()).foreach: file =>
                        val definitions = read(parser, file, library)
                        put(file, definitions)
                        done.incrementAndGet()
                        found += file -> definitions
                  catch
                     case _: OutOfMemoryError => starve()

                  found.result()
            ,
            workers,
         )

      CompletableFuture.allOf(chunks*).thenApply(_ => chunks.flatMap(_.join()))

   private def hungry(): Boolean =
      starved.get || Memory.low && { starve(); true }

   private def starve(): Unit =
      if starved.compareAndSet(false, true) then
         Log.warn(s"Stopped indexing `$root`: xide is running out of memory, some ${tree.support.name} definitions will not be found")

   private def read(parser: Parser, file: Path, library: Boolean): Vector[Definition] =
      try
         val text = Files.readString(file)
         tree.parse(parser, text)(parsed => tree.definitions(parsed, text, file, library)).getOrElse(Vector.empty) ++ tree.fileDefinition(file, library)
      catch
         case NonFatal(_) => Vector.empty

   private def put(file: Path, found: Vector[Definition]): Unit = synchronized:
      files.get(file).foreach: old =>
         old.map(_.name).distinct.foreach: name =>
            val left = names.getOrElse(name, Vector.empty).filterNot(_.file == file)
            if left.isEmpty then names -= name else names(name) = left

         old.flatMap(_.container).distinct.foreach: owner =>
            val left = owned.getOrElse(owner, Vector.empty).filterNot(_.file == file)
            if left.isEmpty then owned -= owner else owned(owner) = left

      files(file) = found
      found.groupBy(_.name).foreach((name, defined) => names(name) = names.getOrElse(name, Vector.empty) ++ defined)
      found.filter(_.kind != "file").groupBy(_.container).foreach:
         case (Some(owner), defined) => owned(owner) = owned.getOrElse(owner, Vector.empty) ++ defined
         case (None, _) => ()

object SymbolIndex:

   private val chunk = 32
   private val skipped = Set("target", "node_modules")
   private val skippedInLibraries = Set("tests", "benches", "examples")

   def sources(root: Path, tree: SymbolTree, library: Boolean): Sources =
      if !Files.isDirectory(root) then Sources(Vector.empty, Fingerprint(0, 0, 0))
      else
         val found = Vector.newBuilder[Path]
         var size = 0L
         var modified = 0L

         discard(Files.walkFileTree(root, new SimpleFileVisitor[Path]:
            override def preVisitDirectory(dir: Path, attrs: BasicFileAttributes): FileVisitResult =
               val name = Option(dir.getFileName).fold("")(_.toString)
               val skip = dir != root && (name.startsWith(".") || skipped(name) || library && skippedInLibraries(name))
               if skip then FileVisitResult.SKIP_SUBTREE else FileVisitResult.CONTINUE

            override def visitFile(file: Path, attrs: BasicFileAttributes): FileVisitResult =
               if attrs.isRegularFile && tree.support.claims(file) then
                  found += Workspace.normalize(file)
                  size += attrs.size
                  modified = Math.max(modified, attrs.lastModifiedTime.toMillis)

               FileVisitResult.CONTINUE

            override def visitFileFailed(file: Path, e: IOException): FileVisitResult =
               FileVisitResult.CONTINUE
         ))

         val files = found.result()
         Sources(files, Fingerprint(files.size, size, modified))

final case class Sources(files: Vector[Path], fingerprint: Fingerprint)

object Memory:

   private val pools =
      ManagementFactory.getMemoryPoolMXBeans.asScala.toList.filter: pool =>
         pool.getType == MemoryType.HEAP && pool.isCollectionUsageThresholdSupported && pool.getUsage.getMax > 0

   pools.foreach(pool => pool.setCollectionUsageThreshold((pool.getUsage.getMax * 0.75).toLong))

   def low: Boolean =
      pools.exists(_.isCollectionUsageThresholdExceeded)

   def trim(): Unit =
      if System.getProperty("os.name").toLowerCase.contains("linux") then
         try
            val linker = Linker.nativeLinker()
            linker.defaultLookup().find("malloc_trim").ifPresent: symbol =>
               discard(linker.downcallHandle(symbol, FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_LONG)).invokeWithArguments(0L))
         catch
            case NonFatal(e) => Log.warn(s"Cannot trim the native heap: $e")
