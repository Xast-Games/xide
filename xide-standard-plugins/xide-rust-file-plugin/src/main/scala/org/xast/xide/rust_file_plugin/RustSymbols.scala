package org.xast.xide.rust_file_plugin

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit

import scala.collection.concurrent.TrieMap
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

import com.fasterxml.jackson.databind.ObjectMapper

import org.xast.xide.core.diagnostic.TextPosition
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.discard
import org.xast.xide.plugin.{Module, Symbols}

object RustSymbols extends Symbols:

   override lazy val definitions: String =
      RustLanguage.resource("queries/rust/xide-tags.scm")

   override lazy val locals: String =
      RustLanguage.resource("queries/rust/xide-locals.scm")

   override def root(file: Path): Option[Path] =
      if foreign(file) then None
      else
         Iterator.iterate(file.getParent)(_.getParent)
            .takeWhile(_ != null)
            .find(dir => Files.isRegularFile(dir.resolve("Cargo.toml")))
            .map(CargoCheck.root)

   override def libraries(root: Path): List[Path] =
      packages(root) ++ standard(root)

   override def hints(text: String, name: String, at: TextPosition): List[String] =
      val line = text.linesIterator.drop(at.line).nextOption().getOrElse("")
      val qualifier = qualified.findFirstMatchIn(line.take(at.column)).toList.flatMap(_.group(1).split("::").toList)
      val wanted = (name :: qualifier).toSet
      val imported = Imports.of(text).filter(_.path.exists(wanted)).flatMap(_.path)

      (qualifier ++ imported).filterNot(ignored).distinct

   override def module(file: Path): Option[Module] =
      crateOf(file.getParent).map: (dir, name) =>
         val inner = dir.relativize(file).iterator.asScala.map(_.toString).toList match
            case "src" :: rest => rest
            case other         => other

         val stem = inner.last.stripSuffix(".rs")
         val last = if stem == "mod" || inner.size == 1 && (stem == "lib" || stem == "main") then Nil else List(stem)
         val segments = inner.init ++ last

         Module(segments.lastOption.getOrElse(name), canonical(name) :: segments)

   override def scope(text: String, name: String, at: TextPosition, module: List[String]): List[String] =
      val offset = Iterator.iterate(0)(i => text.indexOf('\n', i) + 1).drop(at.line).next() + at.column
      val imports = Imports.of(text)
      val line = text.linesIterator.drop(at.line).nextOption().getOrElse("")

      def resolve(path: List[String], depth: Int = 0): List[String] = path match
         case "crate" :: rest => module.take(1) ++ rest
         case "self" :: rest  => module ++ rest
         case "super" :: _    =>
            val supers = path.takeWhile(_ == "super")
            module.dropRight(supers.size) ++ path.drop(supers.size)
         case first :: rest if depth < 4 && imports.exists(_.name == first) =>
            resolve(imports.find(_.name == first).get.path, depth + 1) ++ rest
         case first :: _ if declared(text, first) => module ++ path
         case first :: rest => canonical(first) :: rest
         case Nil => Nil

      val path = imports.find(_.positions.contains(offset)) match
         case Some(found) =>
            val before = found.path.take(found.positions.indexOf(offset))
            if before.isEmpty then Nil else resolve(before, depth = 4)

         case None if s"\\bmod\\s+$name\\s*;".r.findFirstIn(line).isDefined =>
            module

         case None =>
            qualified.findFirstMatchIn(line.take(at.column)).map(_.group(1).split("::").toList) match
               case Some(qualifier) => resolve(qualifier)
               case None => imports.find(_.name == name).fold(Nil)(found => resolve(found.path.init))

      path.reverse.dropWhile(_.headOption.exists(_.isUpper)).reverse

   private val qualified = """((?:\w+::)+)\s*$""".r
   private val ignored = Set("crate", "self", "super", "as", "pub", "use")
   private val mapper = ObjectMapper()
   private val crates = TrieMap.empty[Path, Option[(Path, String)]]
   private val library = """(?ms)^\[lib\][^\[]*?^name\s*=\s*"([^"]+)"""".r
   private val packaged = """(?ms)^\[package\][^\[]*?^name\s*=\s*"([^"]+)"""".r

   private def canonical(name: String): String =
      if name == "core" || name == "alloc" then "std" else name

   private def declared(text: String, name: String): Boolean =
      s"\\bmod\\s+$name\\b".r.findFirstIn(text).isDefined

   private def crateOf(dir: Path): Option[(Path, String)] =
      if dir == null then None
      else
         crates.getOrElseUpdate(
            dir,
            if Files.isRegularFile(dir.resolve("Cargo.toml")) then Some(dir -> crateName(dir)) else crateOf(dir.getParent),
         )

   private def crateName(dir: Path): String =
      val manifest = Try(Files.readString(dir.resolve("Cargo.toml"))).getOrElse("")
      library.findFirstMatchIn(manifest).orElse(packaged.findFirstMatchIn(manifest)).map(_.group(1))
         .getOrElse(dir.getFileName.toString.replaceFirst("""-\d[\w.+-]*$""", ""))
         .replace('-', '_')

   private val locked = """(?m)^name = "([^"]+)"\nversion = "([^"]+)"(?:\nsource = "([^"]+)")?""".r

   private def cargoHome: Path =
      Option(System.getenv("CARGO_HOME")).map(Path.of(_)).getOrElse(Path.of(System.getProperty("user.home"), ".cargo")).toAbsolutePath.normalize

   private def foreign(file: Path): Boolean =
      val rustup = Option(System.getenv("RUSTUP_HOME")).map(Path.of(_)).getOrElse(Path.of(System.getProperty("user.home"), ".rustup"))
      List(cargoHome.resolve("registry"), cargoHome.resolve("git"), rustup.toAbsolutePath.normalize).exists(file.startsWith)

   private def packages(root: Path): List[Path] =
      val host = run(root, "rustc", "-vV").toOption.flatMap(_.linesIterator.collectFirst { case s"host: $triple" => triple.trim })
      val command = List("cargo", "metadata", "--format-version", "1", "--offline") ++ host.toList.flatMap(List("--filter-platform", _))

      run(root, command*) match
         case Right(output) =>
            val metadata = mapper.readTree(output)
            val members = metadata.path("workspace_members").asScala.map(_.asText()).toSet

            metadata.path("packages").asScala
               .filterNot(node => members(node.path("id").asText()))
               .map(node => Path.of(node.path("manifest_path").asText()).getParent)
               .toList

         case Left(problem) =>
            val found = downloaded(root)
            Log.warn(s"`cargo metadata` failed in `$root` ($problem), indexing ${found.size} downloaded crates from Cargo.lock instead")
            found

   private def downloaded(root: Path): List[Path] =
      val lock = root.resolve("Cargo.lock")
      val text = Try(Files.readString(lock)).getOrElse("")
      val registries = children(cargoHome.resolve("registry").resolve("src"))
      val checkouts = children(cargoHome.resolve("git").resolve("checkouts"))

      locked.findAllMatchIn(text).toList.flatMap: found =>
         Option(found.group(3)).toList.flatMap:
            case source if source.startsWith("registry+") =>
               registries.map(_.resolve(s"${found.group(1)}-${found.group(2)}")).filter(Files.isDirectory(_))

            case source if source.startsWith("git+") && source.contains("#") =>
               val revision = source.substring(source.lastIndexOf('#') + 1).take(7)
               checkouts.map(_.resolve(revision)).filter(Files.isDirectory(_))

            case _ => Nil
      .distinct

   private def children(dir: Path): List[Path] =
      Try(Using.resource(Files.list(dir))(_.iterator.asScala.filter(Files.isDirectory(_)).toList)).getOrElse(Nil)

   private def standard(root: Path): List[Path] =
      run(root, "rustc", "--print", "sysroot").toOption.toList.flatMap: sysroot =>
         val library = Path.of(sysroot.trim, "lib", "rustlib", "src", "rust", "library")
         List("core", "alloc", "std").map(library.resolve).filter(Files.isDirectory(_))

   private def run(dir: Path, command: String*): Either[String, String] =
      Try:
         val errors = Files.createTempFile("xide-rust", ".log")

         try
            val process = ProcessBuilder(command*).directory(dir.toFile).redirectError(errors.toFile).start()
            process.getOutputStream.close()
            val output = String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)

            if process.waitFor(1, TimeUnit.MINUTES) && process.exitValue() == 0 then Right(output)
            else Left(Files.readString(errors).linesIterator.map(_.trim).filter(_.nonEmpty).take(2).mkString(" ").take(200))
         finally
            discard(Files.deleteIfExists(errors))
      .toEither.left.map(_.toString).flatten

final case class Import(name: String, path: List[String], positions: List[Int])

object Imports:

   private val uses = """(?s)\buse\s+([^;]+);""".r
   private val tokens = """\w+|::|[{},*]""".r

   def of(text: String): List[Import] =
      uses.findAllMatchIn(text).toList.flatMap: found =>
         val all = tokens.findAllMatchIn(found.group(1)).map(token => (token.matched, found.start(1) + token.start)).toVector
         Try(Parser(all).tree(Nil)).getOrElse(Nil)

   private final class Parser(all: Vector[(String, Int)]):

      private var at = 0

      private def peek: String = if at < all.size then all(at)._1 else ""

      private def next(): (String, Int) =
         val token = all(at)
         at += 1
         token

      def tree(prefix: List[(String, Int)]): List[Import] =
         if peek == "::" then discard(next())

         peek match
            case "{" =>
               discard(next())
               val found = List.newBuilder[Import]
               while peek != "}" && at < all.size do
                  found ++= tree(prefix)
                  if peek == "," then discard(next())
               discard(next())
               found.result()

            case "*" =>
               discard(next())
               Nil

            case _ =>
               val segment = next()
               val path = prefix :+ segment

               if peek == "::" then
                  discard(next())
                  tree(path)
               else
                  val alias = if peek == "as" then
                     discard(next())
                     Some(next()._1)
                  else None

                  val (kept, name) =
                     if segment._1 == "self" then (prefix, prefix.lastOption.fold("self")(_._1))
                     else (path, segment._1)

                  List(Import(alias.getOrElse(name), kept.map(_._1), path.map(_._2)))
