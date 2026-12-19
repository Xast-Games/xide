package org.xast.xide.ui.utils

import java.awt.Color

import com.formdev.flatlaf.intellijthemes.materialthemeuilite.FlatMTGitHubDarkIJTheme

import org.xast.xide.core.config.XideConfig
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.discard
import org.xast.xide.ui.syntax.SyntaxTheme

final case class XideTheme(
   name: String,
   setup: () => Unit,
   editorBackground: Option[Color],
   editorForeground: Color,
   focus: Color,
   syntax: SyntaxTheme,
)

object XideTheme:

   final val section: String = "appearance"
   final val key: String = "theme"

   val sosumi: XideTheme = XideTheme(
      name             = "Sosumi",
      setup            = () => discard(FlatMTGitHubDarkIJTheme.setup()),
      editorBackground = Some(Color(0x1e1f23)),
      editorForeground = Color(0xd0d0d4),
      focus            = Color(172, 108, 64, 172),
      syntax           = SyntaxTheme.sosumi,
   )

   val frutiger: XideTheme = XideTheme(
      name             = "Frutiger",
      setup            = () => discard(FlatMTGitHubDarkIJTheme.setup()),
      editorBackground = None,
      editorForeground = Color.WHITE,
      focus            = Color(172, 108, 64, 172),
      syntax           = SyntaxTheme.frutiger,
   )

   val all: List[XideTheme] = List(sosumi, frutiger)

   def of(config: XideConfig): XideTheme =
      config.string(section, key).fold(sosumi): name =>
         all.find(_.name.equalsIgnoreCase(name.trim)).getOrElse:
            Log.warn(s"Unknown theme `$name` in `config.$section.$key`, using ${sosumi.name}. Themes: ${all.map(_.name).mkString(", ")}")
            sosumi
