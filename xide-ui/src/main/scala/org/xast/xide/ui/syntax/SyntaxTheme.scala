package org.xast.xide.ui.syntax

import java.awt.Color

final case class SyntaxTheme(colors: Map[String, Color]):

   def color(capture: String): Option[Color] =
      colors.get(capture).orElse:
         val dot = capture.lastIndexOf('.')
         if dot < 0 then None else color(capture.substring(0, dot))

object SyntaxTheme:

   val sosumi: SyntaxTheme =
      val keyword = Color(0xe2a18f)
      val method = Color(0x78a4f1)
      val annotation = Color(0xb9c889)
      val constant = Color(0xe55cbe)
      val regular = Color(0xd0d0d4)

      SyntaxTheme(Map(
         "keyword"                  -> keyword,
         "type"                     -> regular,
         "constructor"              -> regular,
         "function"                 -> method,
         "function.macro"           -> method,
         "string"                   -> Color(0x84ba8c),
         "escape"                   -> keyword,
         "comment"                  -> Color(0x8f9399),
         "comment.documentation"    -> Color(0x72987f),
         "constant"                 -> constant,
         "constant.numeric"         -> Color(0x39c5d2),
         "constant.builtin.boolean" -> keyword,
         "attribute"                -> annotation,
         "label"                    -> Color(0x27babf),
         "property"                 -> constant,
         "variable.builtin"         -> keyword,
         "variable.parameter"       -> regular,
      ))

   val frutiger: SyntaxTheme = SyntaxTheme(Map(
      "keyword"               -> Color(0xc792ea),
      "type"                  -> Color(0x6fc3df),
      "constructor"           -> Color(0x6fc3df),
      "function"              -> Color(0x82aaff),
      "function.macro"        -> Color(0x89ddff),
      "string"                -> Color(0xa5d6a7),
      "escape"                -> Color(0xffb86c),
      "comment"               -> Color(0x7f8796),
      "comment.documentation" -> Color(0x8f9bb0),
      "constant"              -> Color(0xffb86c),
      "attribute"             -> Color(0xe6c07b),
      "label"                 -> Color(0xe6c07b),
      "property"              -> Color(0x9fd6cf),
      "variable.builtin"      -> Color(0xf07178),
      "variable.parameter"    -> Color(0xe3cfa5),
   ))
