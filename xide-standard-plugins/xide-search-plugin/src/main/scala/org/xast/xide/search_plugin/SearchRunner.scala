package org.xast.xide.search_plugin

import java.nio.file.Path
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicBoolean
import java.util.regex.Pattern
import javax.swing.Timer

import scala.swing.Swing
import scala.util.control.NonFatal

import org.xast.xide.core.file.TextFile
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.discard
import org.xast.xide.plugin.{TextEdit, XideHost}

final class SearchRunner(host: XideHost, dispatch: SearchEvent => Unit):

   private var pending = ConcurrentLinkedQueue[FileMatches]()
   private val debounce = new Timer(250, _ => dispatch(SearchEvent.SearchRequested))
   private val drain = new Timer(100, _ => flush())
   private var stop = AtomicBoolean(false)
   private var current = 0

   debounce.setRepeats(false)

   def run(effect: SearchEffect): Unit = effect match
      case SearchEffect.Debounce =>
         debounce.restart()

      case SearchEffect.Cancel =>
         cancel()

      case SearchEffect.Start(run, folder, pattern, files) =>
         cancel()
         start(run, folder, pattern, files)

      case SearchEffect.Replace(files, pattern, replacement, regex) =>
         cancel()
         replace(files, pattern, replacement, regex)

   private def start(run: Int, folder: Path, pattern: Pattern, files: FileFilter): Unit =
      val stopped = AtomicBoolean(false)
      val queue = ConcurrentLinkedQueue[FileMatches]()
      val open = openContents()

      stop = stopped
      pending = queue
      current = run
      drain.start()

      discard(Thread.ofVirtual().name("xide-search").start: () =>
         val limited =
            try
               val config = host.config
               val filter = files.excluding(SearchSettings.exclude.read(config).flatMap(Globs.parse))
               val listed = SearchFiles.list(folder, SearchSettings.ignoreFiles.read(config))
               Searcher.run(folder, listed, pattern, filter, open, SearchSettings.maxResults.read(config).toInt, () => stopped.get, found => discard(queue.add(found)))
            catch
               case NonFatal(e) =>
                  Log.error("Search failed", e)
                  false

         Swing.onEDT:
            if !stopped.get then
               flush()
               drain.stop()
               dispatch(SearchEvent.Finished(run, limited))
      )

   private def cancel(): Unit =
      debounce.stop()
      stop.set(true)
      drain.stop()
      pending.clear()

   private def flush(): Unit =
      val batch = Iterator.continually(pending.poll()).takeWhile(_ != null).toVector
      if batch.nonEmpty then dispatch(SearchEvent.Found(current, batch))

   private def replace(files: Vector[Path], pattern: Pattern, replacement: String, regex: Boolean): Unit =
      val editors = host.openEditors.map(editor => editor.file -> editor.session).toMap
      val (inEditors, onDisk) = files.partition(editors.contains)

      inEditors.foreach: file =>
         editors(file).document match
            case Some(document) =>
               val edits = Replacer.edits(document.content, pattern, replacement, regex)
               if edits.nonEmpty then document.replace(edits)

            case None =>
               Log.warn(s"Search: `$file` is open in an editor that cannot replace text, it was left as it is")

      discard(Thread.ofVirtual().name("xide-replace").start: () =>
         onDisk.foreach(file => replaceOnDisk(file, pattern, replacement, regex))
         Swing.onEDT(dispatch(SearchEvent.SearchRequested))
      )

   private def replaceOnDisk(file: Path, pattern: Pattern, replacement: String, regex: Boolean): Unit =
      TextFile.read(file).flatMap: (content, format) =>
         val edits: Vector[TextEdit] = Replacer.edits(content, pattern, replacement, regex)
         if edits.isEmpty then Right(()) else TextFile.write(file, Replacer.apply(content, edits), format)
      .left.foreach(error => Log.error(s"Search: cannot replace in `$file`: ${error.message}"))

   private def openContents(): Map[Path, String] =
      host.openEditors.flatMap(editor => editor.session.document.map(document => editor.file -> document.content)).toMap
