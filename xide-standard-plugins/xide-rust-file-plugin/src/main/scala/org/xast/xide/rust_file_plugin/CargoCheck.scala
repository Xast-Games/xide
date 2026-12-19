package org.xast.xide.rust_file_plugin

import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*
import scala.util.Try

import com.fasterxml.jackson.databind.{JsonNode, ObjectMapper}

import org.xast.xide.core.diagnostic.{Diagnostic, Severity, TextPosition, TextRange}
import org.xast.xide.plugin.Checker

object CargoCheck extends Checker:

   override def name: String = "cargo"

   override def markers: List[String] = List("Cargo.toml")

   override def command: List[String] =
      List("cargo", "check", "--workspace", "--all-targets", "--message-format=json")

   override def root(marked: Path): Path =
      Iterator.iterate(marked)(_.getParent)
         .takeWhile(_ != null)
         .find(isWorkspace)
         .getOrElse(marked)

   override def parse(output: String, root: Path): Map[Path, Vector[Diagnostic]] =
      output.linesIterator
         .filter(_.startsWith("{"))
         .flatMap(line => Try(mapper.readTree(line)).toOption)
         .filter(_.path("reason").asText() == "compiler-message")
         .flatMap(node => diagnostic(node.path("message"), root))
         .toVector
         .distinct
         .groupMap(_._1)(_._2)

   private val mapper = ObjectMapper()

   private def isWorkspace(dir: Path): Boolean =
      val manifest = dir.resolve("Cargo.toml")
      Files.isRegularFile(manifest) && Try(Files.readString(manifest)).toOption.exists(_.linesIterator.exists(_.trim == "[workspace]"))

   private def diagnostic(message: JsonNode, root: Path): Option[(Path, Diagnostic)] =
      for
         severity    <- severity(message.path("level").asText())
         primary     <- message.path("spans").asScala.find(_.path("is_primary").asBoolean())
         (file, span) <- located(primary, root)
      yield
         val label = Option(span.path("label").asText(null)).filter(_.nonEmpty)
         val text = message.path("message").asText() + label.fold("")(": " + _)

         file -> Diagnostic(range(span), severity, text)

   private def located(span: JsonNode, root: Path): Option[(Path, JsonNode)] =
      Iterator.iterate(Option(span))(_.map(_.path("expansion").path("span")).filterNot(_.isMissingNode))
         .takeWhile(_.isDefined)
         .flatten
         .map(span => root.resolve(span.path("file_name").asText()).normalize -> span)
         .find((file, _) => Files.isRegularFile(file))

   private def range(span: JsonNode): TextRange =
      def at(line: String, column: String) =
         TextPosition(span.path(line).asInt(1) - 1, span.path(column).asInt(1) - 1)

      TextRange(at("line_start", "column_start"), at("line_end", "column_end"))

   private def severity(level: String): Option[Severity] = level match
      case "error" | "error: internal compiler error" => Some(Severity.Error)
      case "warning"                                  => Some(Severity.Warning)
      case "note" | "help"                            => Some(Severity.Info)
      case _                                          => None
