package org.xast.xide.ui.navigation

import java.io.{BufferedInputStream, BufferedOutputStream, DataInputStream, DataOutputStream}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}
import java.security.MessageDigest
import java.util.HexFormat
import java.util.zip.{GZIPInputStream, GZIPOutputStream}

import scala.util.Using
import scala.util.control.NonFatal

import org.xast.xide.core.diagnostic.{TextPosition, TextRange}
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.{XideDirs, discard}

final class SymbolCache(dir: Path, queries: String):

   def load(root: Path, fingerprint: Fingerprint): Option[Map[Path, Vector[Definition]]] =
      val file = fileOf(root)

      if !Files.isRegularFile(file) then None
      else
         try
            Using.resource(DataInputStream(BufferedInputStream(GZIPInputStream(Files.newInputStream(file))))): in =>
               Option.when(in.readInt() == SymbolCache.version && in.readUTF() == queries && Fingerprint.read(in) == fingerprint):
                  Vector.fill(in.readInt()):
                     val path = root.resolve(in.readUTF())
                     path -> Vector.fill(in.readInt())(SymbolCache.readDefinition(in, path))
                  .toMap
         catch
            case NonFatal(_) => None

   def save(root: Path, fingerprint: Fingerprint, found: Vector[(Path, Vector[Definition])]): Unit =
      try
         Files.createDirectories(dir)
         val temporary = Files.createTempFile(dir, "symbols", ".tmp")

         Using.resource(DataOutputStream(BufferedOutputStream(GZIPOutputStream(Files.newOutputStream(temporary))))): out =>
            out.writeInt(SymbolCache.version)
            out.writeUTF(queries)
            fingerprint.write(out)
            out.writeInt(found.size)

            found.foreach: (path, definitions) =>
               out.writeUTF(root.relativize(path).toString)
               out.writeInt(definitions.size)
               definitions.foreach(SymbolCache.writeDefinition(out, _))

         discard(Files.move(temporary, fileOf(root), StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE))
      catch
         case NonFatal(e) => Log.warn(s"Cannot cache the symbols of `$root`: $e")

   private def fileOf(root: Path): Path =
      dir.resolve(SymbolCache.hash(root.toString) + ".bin")

object SymbolCache:

   private val version = 6

   def of(tree: SymbolTree): SymbolCache =
      SymbolCache(XideDirs.cache.resolve("symbols").resolve(tree.support.id.value), hash(tree.symbols.definitions))

   private def hash(text: String): String =
      HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(text.getBytes(StandardCharsets.UTF_8))).take(32)

   private def writeDefinition(out: DataOutputStream, definition: Definition): Unit =
      out.writeUTF(definition.name)
      out.writeUTF(definition.kind)
      out.writeUTF(definition.container.getOrElse(""))
      out.writeUTF(definition.signature.getOrElse(""))
      out.writeInt(definition.range.start.line)
      out.writeInt(definition.range.start.column)
      out.writeInt(definition.range.end.line)
      out.writeInt(definition.range.end.column)

   private def readDefinition(in: DataInputStream, file: Path): Definition =
      val name = in.readUTF()
      val kind = in.readUTF()
      val container = Option(in.readUTF()).filter(_.nonEmpty)
      val signature = Option(in.readUTF()).filter(_.nonEmpty).map(_.intern)
      val start = TextPosition(in.readInt(), in.readInt())
      val end = TextPosition(in.readInt(), in.readInt())

      Definition(name, file, TextRange(start, end), kind, container, library = true, signature)

final case class Fingerprint(files: Int, size: Long, modified: Long):

   def write(out: DataOutputStream): Unit =
      out.writeInt(files)
      out.writeLong(size)
      out.writeLong(modified)

object Fingerprint:

   def read(in: DataInputStream): Fingerprint =
      Fingerprint(in.readInt(), in.readLong(), in.readLong())
