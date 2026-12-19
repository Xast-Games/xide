package org.xast.xide.plugin

import java.nio.file.Path

import org.xast.xide.core.diagnostic.Diagnostic

trait LanguageSupport:
   def id: LanguageId
   def name: String
   def claims(file: Path): Boolean
   def grammar: Grammar
   def checker: Option[Checker] = None

final case class LanguageId(value: String)

final case class Grammar(
   library: String,
   symbol: String,
   highlights: String,
)

trait Checker:
   def name: String
   def markers: List[String]
   def command: List[String]
   def root(marked: Path): Path = marked
   def parse(output: String, root: Path): Map[Path, Vector[Diagnostic]]
