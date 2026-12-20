package org.xast.xide.ui.utils

import java.awt.{Color, Dimension, Font, Image}
import java.awt.font.TextAttribute
import java.awt.image.BufferedImage
import java.io.InputStream
import java.nio.file.{Files, Path}
import javax.swing.UIManager

import scala.util.Using
import scala.util.control.NonFatal

import com.formdev.flatlaf.extras.FlatSVGIcon

import org.xast.xide.core.config.{Setting, SettingKind}

final case class XideStyle(
   uiFont: Font,
   codeFont: Font,
   favicon: Image,
   windowSize: Dimension,
   theme: XideTheme,
   editorFontSize: Float,
):

   def backgroundColor: Color = UIManager.getColor("Panel.background")

   def isDarkTheme: Boolean =
      val bg = backgroundColor
      0.299 * bg.getRed + 0.587 * bg.getGreen + 0.114 * bg.getBlue < 128

   def shiftAccent(fraction: Float): Color =
      if isDarkTheme then XideStyle.darken(backgroundColor, fraction)
      else XideStyle.lighten(backgroundColor, fraction)

object XideStyle:

   val sideBarWidth: Int = 150
   val bottomBarHeight: Int = 150
   val iconSize: Int = 18

   private val uiFontPath = "fonts/inter/inter.ttf"
   private val codeFontPath = "fonts/iosevka-xast/IosevkaXast-Medium.ttf"
   private val faviconPath = "icons/logo.svg"
   private val devResourceRoots = List(Path.of("src", "main", "resources"), Path.of("xide-ui", "src", "main", "resources"))

   private var current: Option[XideStyle] = None

   def getCurrent(): XideStyle =
      current.getOrElse(throw IllegalStateException("XideStyle not set. Call XideStyle.setCurrent() before accessing the current style."))

   def setCurrent(style: XideStyle): Unit =
      current = Some(style)

   val fontSize: Setting[Long] =
      Setting("editor", "fontSize", "Font size", "Size of the code font in points", 22L, SettingKind.Number(8, 72), restart = true)

   def defaultStyle(theme: XideTheme, editorFontSize: Float = 22f): XideStyle = XideStyle(
      uiFont     = loadFont(uiFontPath, 16f, ligatures = false),
      codeFont   = loadFont(codeFontPath, 14f, ligatures = true),
      favicon    = loadImage(faviconPath),
      windowSize = Dimension(1600, 900),
      theme      = theme,
      editorFontSize = editorFontSize,
   )

   def lighten(color: Color, fraction: Float): Color =
      mapChannels(color)(channel => channel + ((255 - channel) * fraction).toInt)

   def darken(color: Color, fraction: Float): Color =
      mapChannels(color)(channel => channel - (channel * fraction).toInt)

   private def mapChannels(color: Color)(f: Int => Int): Color =
      def channel(value: Int) = f(value).max(0).min(255)
      Color(channel(color.getRed), channel(color.getGreen), channel(color.getBlue))

   private def loadFont(path: String, size: Float, ligatures: Boolean): Font =
      try
         Using.resource(openResource(path)): stream =>
            val font = Font.createFont(Font.TRUETYPE_FONT, stream).deriveFont(size)

            if ligatures then font.deriveFont(java.util.Map.of(TextAttribute.LIGATURES, TextAttribute.LIGATURES_ON))
            else font
      catch
         case NonFatal(e) => throw IllegalStateException(s"Failed to load font: $path", e)

   private def loadImage(path: String): Image =
      val icon = FlatSVGIcon(path, iconSize, iconSize)
      val image = BufferedImage(icon.getIconWidth, icon.getIconHeight, BufferedImage.TYPE_INT_ARGB)
      val g = image.createGraphics()

      icon.paintIcon(null, g, 0, 0)
      g.dispose()
      image

   private def openResource(path: String): InputStream =
      val name = path.stripPrefix("/")

      Option(getClass.getResourceAsStream("/" + name))
         .orElse(Option(Thread.currentThread.getContextClassLoader).flatMap(loader => Option(loader.getResourceAsStream(name))))
         .orElse(devResourceRoots.map(_.resolve(name)).find(Files.isRegularFile(_)).map(Files.newInputStream(_)))
         .getOrElse(throw IllegalStateException(s"Resource not found: $path"))
