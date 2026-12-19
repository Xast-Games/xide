package org.xast.xide.plugin

import java.nio.file.Path

import org.xast.xide.core.diagnostic.{Diagnostic, TextPosition}

trait LanguageSupport:
   def id: LanguageId
   def name: String
   def claims(file: Path): Boolean
   def grammar: Grammar
   def checker: Option[Checker] = None
   def symbols: Option[Symbols] = None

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

trait Symbols:
   def definitions: String
   def locals: String
   def root(file: Path): Option[Path]
   def libraries(root: Path): List[Path]
   def hints(text: String, name: String, at: TextPosition): List[String]
   def module(file: Path): Option[Module] = None
   def scope(text: String, name: String, at: TextPosition, module: List[String]): List[String] = Nil

final case class Module(name: String, path: List[String])
