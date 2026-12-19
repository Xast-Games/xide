package org.xast.xide.rust_file_plugin

import java.nio.charset.StandardCharsets
import java.nio.file.Path

import scala.util.Using

import org.xast.xide.plugin.{Checker, Contribution, Grammar, LanguageId, LanguageSupport, PluginId, Symbols, XidePlugin}

class RustFilePlugin extends XidePlugin:

   override def id: PluginId = PluginId("rust-file")

   override def name: String = "Rust"

   override def contributions: List[Contribution] = List(Contribution.Language(RustLanguage))

object RustLanguage extends LanguageSupport:

   override def id: LanguageId = LanguageId("rust")

   override def name: String = "Rust"

   override def claims(file: Path): Boolean =
      Option(file.getFileName).exists(_.toString.endsWith(".rs"))

   override lazy val grammar: Grammar = Grammar(
      library    = "tree-sitter-rust",
      symbol     = "tree_sitter_rust",
      highlights = resource("queries/rust/xide-highlights.scm") + "\n" + resource("queries/rust/highlights.scm"),
   )

   override def lineComment: Option[String] = Some("//")

   override def checker: Option[Checker] = Some(CargoCheck)

   override def symbols: Option[Symbols] = Some(RustSymbols)

   def resource(path: String): String =
      val stream = Option(getClass.getClassLoader.getResourceAsStream(path))
         .getOrElse(throw IllegalStateException(s"no $path on the classpath"))

      Using.resource(stream)(stream => String(stream.readAllBytes(), StandardCharsets.UTF_8))
