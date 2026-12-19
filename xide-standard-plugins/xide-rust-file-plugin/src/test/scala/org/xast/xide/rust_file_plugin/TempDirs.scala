package org.xast.xide.rust_file_plugin

import java.io.{IOException, UncheckedIOException}
import java.nio.file.{Files, Path}

object TempDirs:

   def delete(root: Path): Unit =
      val deleted = Iterator.range(0, 20).exists: _ =>
         try
            if Files.exists(root) then Files.walk(root).sorted(java.util.Comparator.reverseOrder()).forEach(Files.deleteIfExists(_): Unit)
            true
         catch
            case _: IOException | _: UncheckedIOException =>
               Thread.sleep(100)
               false

      if !deleted then throw IOException(s"Cannot delete `$root`")
