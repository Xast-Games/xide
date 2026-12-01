package org.xast.xide.ui.syntax

import java.lang.foreign.Arena
import java.nio.file.Path

import scala.collection.mutable
import scala.util.control.NonFatal

import io.github.treesitter.jtreesitter.{Language, Query}

import org.xast.xide.core.log.Log
import org.xast.xide.plugin.{LanguageId, LanguageSupport}

final class SyntaxLanguage private (
   val support: LanguageSupport,
   val language: Language,
   val highlights: Query,
)

object SyntaxLanguage:

   private val loaded = mutable.Map.empty[LanguageId, Option[SyntaxLanguage]]

   def forFile(languages: List[LanguageSupport], file: Path): Option[SyntaxLanguage] =
      languages.find(claims(_, file)).flatMap(of)

   def of(support: LanguageSupport): Option[SyntaxLanguage] =
      loaded.synchronized(loaded.getOrElseUpdate(support.id, load(support)))

   private def load(support: LanguageSupport): Option[SyntaxLanguage] =
      try
         val grammar = support.grammar

         NativeLibrary.load(grammar.library, support.getClass.getClassLoader, Arena.global()) match
            case Right(symbols) =>
               val language = Language.load(symbols, grammar.symbol)
               Some(SyntaxLanguage(support, language, new Query(language, grammar.highlights)))

            case Left(problem) =>
               Log.error(s"Cannot load the ${support.name} grammar: $problem")
               None
      catch
         case e: LinkageError =>
            Log.error(s"Cannot load the ${support.name} grammar", e)
            None
         case NonFatal(e) =>
            Log.error(s"Cannot load the ${support.name} grammar", e)
            None

   private def claims(support: LanguageSupport, file: Path): Boolean =
      try
         support.claims(file)
      catch
         case NonFatal(e) =>
            Log.error(s"Language `${support.id.value}` failed on `$file`", e)
            false
