package org.xast.xide.plugin

import java.nio.file.Path

trait LanguageSupport:
   def id: LanguageId
   def name: String
   def claims(file: Path): Boolean
   def grammar: Grammar

final case class LanguageId(value: String)

final case class Grammar(
   library: String,
   symbol: String,
   highlights: String,
)
