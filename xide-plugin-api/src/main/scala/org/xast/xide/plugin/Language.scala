package org.xast.xide.plugin

import java.nio.file.Path

import org.xast.xide.core.diagnostic.{Diagnostic, TextPosition}

trait LanguageSupport:
   def id: LanguageId
   def name: String
   def claims(file: Path): Boolean
   def grammar: Grammar
   def lineComment: Option[String] = None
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
   def hidden(file: Path): Boolean = false
   def scope(text: String, name: String, at: TextPosition, module: List[String]): List[String] = Nil
   def receiver(text: String, at: TextPosition, declarations: Declarations): Option[String] = None
   def origin(text: String, name: String, module: List[String]): List[String] = Nil
   def offTarget(file: Path): Boolean = false
   def expected(text: String, at: TextPosition): Option[String] = None
   def normalize(text: String): String = text
   def keywords: List[String] = Nil
   def importing(text: String, from: Path, definedIn: Path, name: String, kind: String): Option[TextEdit] = None
   def completion(text: String, at: TextPosition, module: List[String], declarations: Declarations): Target

final case class Module(name: String, path: List[String])

enum Target:
   case Names(imported: List[String])
   case Members(owners: List[String])
   case Inside(module: List[String])
   case Declared

trait Declarations:
   def find(name: String, container: Option[String]): List[Declaration]

final case class Declaration(name: String, kind: String, container: Option[String], signature: Option[String], library: Boolean = false)
