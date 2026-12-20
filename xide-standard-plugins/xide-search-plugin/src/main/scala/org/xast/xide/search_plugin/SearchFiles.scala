package org.xast.xide.search_plugin

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*
import scala.util.Using
import scala.util.control.NonFatal

object SearchFiles:

   private val skipped = Set(".git", "node_modules", "target", ".bloop", ".metals", ".bsp", ".gradle", ".idea")

   def list(root: Path, ignoreFiles: Boolean = true): Vector[Path] =
      (if ignoreFiles then tracked(root) else None).getOrElse(walk(root))

   private def tracked(root: Path): Option[Vector[Path]] =
      if !insideGit(root) then None
      else
         gitFiles(root).map: listed =>
            listed.flatMap: file =>
               if Files.isDirectory(file) then tracked(file).getOrElse(walk(file))
               else if Files.isRegularFile(file) then Vector(file)
               else Vector.empty

   private def gitFiles(root: Path): Option[Vector[Path]] =
      try
         val process = ProcessBuilder("git", "ls-files", "-z", "--cached", "--others", "--exclude-standard")
            .directory(root.toFile)
            .redirectError(ProcessBuilder.Redirect.DISCARD)
            .start()

         val output = Using.resource(process.getInputStream)(_.readAllBytes())

         Option.when(process.waitFor() == 0):
            String(output, StandardCharsets.UTF_8).split('\u0000').toVector.filter(_.nonEmpty).distinct.map(root.resolve)
      catch
         case _: IOException | _: InterruptedException => None

   private def insideGit(dir: Path): Boolean =
      Iterator.iterate(dir.toAbsolutePath)(_.getParent).takeWhile(_ != null).exists(parent => Files.exists(parent.resolve(".git")))

   private def walk(root: Path): Vector[Path] =
      try
         Using.resource(Files.walk(root)):
            _.iterator.asScala
               .filter(file => !root.relativize(file).iterator.asScala.exists(part => skipped.contains(part.toString)))
               .filter(Files.isRegularFile(_))
               .toVector
      catch
         case NonFatal(_) => Vector.empty
