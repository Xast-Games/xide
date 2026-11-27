package org.xast.xide.folder_tree_plugin

import java.io.IOException
import java.nio.file.{ClosedWatchServiceException, FileSystems, Files, Path, WatchKey, WatchService}
import java.nio.file.StandardWatchEventKinds.{ENTRY_CREATE, ENTRY_DELETE, OVERFLOW}
import java.util.concurrent.{ConcurrentHashMap, TimeUnit}

import scala.jdk.CollectionConverters.*

import org.xast.xide.core.log.Log

final class DirectoryWatcher private (service: WatchService, changed: Set[Path] => Unit) extends AutoCloseable:

   private val registered = ConcurrentHashMap.newKeySet[Path]()
   private val thread = Thread(() => watch(), "FolderTree-WatchService")

   thread.setDaemon(true)

   def register(directory: Path): Unit =
      val dir = directory.toAbsolutePath.normalize

      if registered.add(dir) then
         try
            val _ = dir.register(service, ENTRY_CREATE, ENTRY_DELETE)
         catch
            case e: IOException =>
               registered.remove(dir)
               Log.error(s"Cannot watch `$dir`", e)
            case _: ClosedWatchServiceException =>
               val _ = registered.remove(dir)

   override def close(): Unit =
      thread.interrupt()

      try service.close()
      catch case e: IOException => Log.error("Cannot close file system watch service", e)

   private def watch(): Unit =
      try
         var watching = true

         while watching && !Thread.currentThread.isInterrupted do
            val keys = Iterator
               .iterate(service.take())(_ => service.poll(100, TimeUnit.MILLISECONDS))
               .takeWhile(_ != null)
               .toList

            changed(keys.flatMap(handle).toSet)
            watching = !registered.isEmpty
      catch
         case _: InterruptedException | _: ClosedWatchServiceException => ()

   private def handle(key: WatchKey): List[Path] =
      val dir = key.watchable.asInstanceOf[Path]

      key.pollEvents.asScala.filter(_.kind != OVERFLOW).foreach: event =>
         val path = dir.resolve(event.context.asInstanceOf[Path]).normalize

         if event.kind == ENTRY_CREATE && Files.isDirectory(path) then
            register(path)

      if key.reset() then
         List(dir)
      else
         registered.remove(dir.toAbsolutePath.normalize)
         Option(dir.getParent).toList

object DirectoryWatcher:

   def start(root: Path, changed: Set[Path] => Unit): Option[DirectoryWatcher] =
      try
         val watcher = DirectoryWatcher(FileSystems.getDefault.newWatchService, changed)
         watcher.register(root)
         watcher.thread.start()
         Some(watcher)
      catch
         case e: IOException =>
            Log.error("Cannot start file system watch service", e)
            None
