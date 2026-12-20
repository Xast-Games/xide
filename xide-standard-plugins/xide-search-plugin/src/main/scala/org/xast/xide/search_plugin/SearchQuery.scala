package org.xast.xide.search_plugin

import java.util.regex.{Pattern, PatternSyntaxException}

final case class SearchQuery(
   text: String,
   matchCase: Boolean = false,
   wholeWord: Boolean = false,
   regex: Boolean = false,
   include: String = "",
   exclude: String = "",
):

   def pattern: Either[String, Pattern] =
      val body = if regex then text else Pattern.quote(text)
      val bounded = if wholeWord then s"(?<![\\p{L}\\p{N}_])(?:$body)(?![\\p{L}\\p{N}_])" else body
      val flags = if matchCase then 0 else Pattern.CASE_INSENSITIVE | Pattern.UNICODE_CASE

      try Right(Pattern.compile(bounded, flags))
      catch
         case e: PatternSyntaxException => Left(e.getDescription)

   def files: FileFilter =
      FileFilter(Globs.parse(include), Globs.parse(exclude))

   def replacement(text: String): String =
      if regex then text.replace("\\n", "\n").replace("\\t", "\t") else text

final class FileFilter(include: List[Pattern], exclude: List[Pattern]):

   def excluding(more: List[Pattern]): FileFilter =
      FileFilter(include, exclude ++ more)

   def accepts(relative: String): Boolean =
      val path = relative.replace('\\', '/')
      (include.isEmpty || include.exists(_.matcher(path).matches)) && !exclude.exists(_.matcher(path).matches)

object Globs:

   def parse(globs: String): List[Pattern] =
      split(globs).map(_.trim).filter(_.nonEmpty).map(compile)

   def compile(glob: String): Pattern =
      val rooted = glob.startsWith("/") || glob.startsWith("./")
      val body = toRegex(glob.stripPrefix("./").stripPrefix("/").stripSuffix("/"))
      val prefix = if rooted then "" else "(?:.*/)?"
      Pattern.compile(s"$prefix$body(?:/.*)?")

   private def toRegex(glob: String): String =
      val out = StringBuilder()
      var index = 0
      var braces = 0

      while index < glob.length do
         glob(index) match
            case '*' if glob.startsWith("**/", index) =>
               out ++= "(?:.*/)?"
               index += 2

            case '*' if glob.startsWith("**", index) =>
               out ++= ".*"
               index += 1

            case '*' => out ++= "[^/]*"
            case '?' => out ++= "[^/]"

            case '{' =>
               braces += 1
               out ++= "(?:"

            case '}' if braces > 0 =>
               braces -= 1
               out += ')'

            case ',' if braces > 0 => out += '|'

            case '[' =>
               val close = glob.indexOf(']', index + 1)
               if close > index then
                  out ++= glob.substring(index, close + 1).replace("[!", "[^")
                  index = close
               else
                  out ++= "\\["

            case char => out ++= Pattern.quote(char.toString)

         index += 1

      out.toString

   private def split(globs: String): List[String] =
      val parts = List.newBuilder[String]
      val current = StringBuilder()
      var depth = 0

      globs.foreach:
         case ',' if depth == 0 =>
            parts += current.toString
            current.clear()

         case char =>
            if char == '{' then depth += 1
            if char == '}' then depth = (depth - 1).max(0)
            current += char

      parts += current.toString
      parts.result()
