package org.xast.xide.ui.syntax

import java.awt.Color

final case class SyntaxTheme(colors: Map[String, Color]):

   def color(capture: String): Option[Color] =
      colors.get(capture).orElse:
         val dot = capture.lastIndexOf('.')
         if dot < 0 then None else color(capture.substring(0, dot))

object SyntaxTheme:

   def forDarkTheme(dark: Boolean): SyntaxTheme =
      if dark then this.dark else light

   val dark: SyntaxTheme = SyntaxTheme(Map(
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

   val light: SyntaxTheme = SyntaxTheme(Map(
      "keyword"               -> Color(0x8a3fc7),
      "type"                  -> Color(0x0b7a8f),
      "constructor"           -> Color(0x0b7a8f),
      "function"              -> Color(0x2f5bd3),
      "function.macro"        -> Color(0x0a6e9e),
      "string"                -> Color(0x3c7a16),
      "escape"                -> Color(0xb35a00),
      "comment"               -> Color(0x7a7f87),
      "comment.documentation" -> Color(0x6a7385),
      "constant"              -> Color(0xb35a00),
      "attribute"             -> Color(0x946200),
      "label"                 -> Color(0x946200),
      "property"              -> Color(0x1f6f68),
      "variable.builtin"      -> Color(0xc0304a),
      "variable.parameter"    -> Color(0x7a5a1e),
   ))
