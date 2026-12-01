package org.xast.xide.ui.syntax

import java.lang.foreign.{Arena, SymbolLookup}
import java.nio.file.{Files, Path, StandardCopyOption}
import java.security.MessageDigest
import java.util.HexFormat

import scala.util.Using
import scala.util.control.NonFatal

import org.xast.xide.core.utils.{XideDirs, discard}

object NativeLibrary:

   def load(name: String, loader: ClassLoader, arena: Arena): Either[String, SymbolLookup] =
      extract(name, loader).flatMap: file =>
         try
            Right(SymbolLookup.libraryLookup(file, arena))
         catch
            case NonFatal(e) => Left(s"cannot open $file: ${e.getMessage}")

   def resource(name: String): String =
      s"native/$platform/${System.mapLibraryName(name)}"

   def platform: String =
      platformFor(System.getProperty("os.name"), System.getProperty("os.arch"))

   def platformFor(os: String, arch: String): String =
      val system = os.toLowerCase match
         case name if name.contains("win") => "windows"
         case name if name.contains("mac") => "macos"
         case name                         => name.replace(' ', '-')

      val cpu = arch.toLowerCase match
         case "amd64" | "x86_64"  => "x86_64"
         case "aarch64" | "arm64" => "aarch64"
         case other               => other

      s"$system-$cpu"

   private def extract(name: String, loader: ClassLoader): Either[String, Path] =
      val path = resource(name)

      Option(loader.getResourceAsStream(path)) match
         case None =>
            Left(s"no $path on the classpath")

         case Some(stream) =>
            try
               val bytes = Using.resource(stream)(_.readAllBytes())
               val folder = XideDirs.cache.resolve("native")
               val file = folder.resolve(s"${digest(bytes)}-${System.mapLibraryName(name)}")

               if !Files.exists(file) then
                  Files.createDirectories(folder)
                  val temp = Files.createTempFile(folder, name, ".tmp")
                  Files.write(temp, bytes)
                  discard(Files.move(temp, file, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING))

               Right(file)
            catch
               case NonFatal(e) => Left(s"cannot extract $path: ${e.getMessage}")

   private def digest(bytes: Array[Byte]): String =
      HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes)).take(16)
