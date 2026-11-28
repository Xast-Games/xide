package org.xast.xide.ui.editor

import java.awt.Color
import java.nio.file.{Files, Path}

import scala.swing.{Alignment, Component}

import org.xast.xide.core.editor.{EditorError, Intent}
import org.xast.xide.core.utils.LucideIcon
import org.xast.xide.plugin.{Claim, EditorHost, EditorProvider, EditorSession}
import org.xast.xide.ui.components.CenteredLabel
import org.xast.xide.ui.utils.XideStyle

final class BinaryFileSession(file: Path) extends EditorSession:

   override val component: Component =
      val style = XideStyle.getCurrent()
      val name = BinaryFileSession.escape(file.getFileName.toString)

      val label = CenteredLabel(s"<b>$name</b><br><br>This file is binary or not in UTF-8, so it cannot be opened as text.", 480, 16f)

      label.icon                   = LucideIcon.FileX.icon(48, if style.isDarkTheme then Color.LIGHT_GRAY else Color.DARK_GRAY)
      label.verticalTextPosition   = Alignment.Bottom
      label.horizontalTextPosition = Alignment.Center
      label.iconTextGap            = 16
      label

   override def dirty: Boolean = false

   override def handle(intent: Intent): Either[EditorError, Unit] = Right(())

   override def close(): Unit = ()

object BinaryFileSession:

   private def escape(text: String): String =
      text.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")

object BinaryFileProvider extends EditorProvider:

   override def claim(file: Path): Claim =
      if Files.isRegularFile(file) then Claim.Preview else Claim.No

   override def open(file: Path, host: EditorHost): Either[EditorError, EditorSession] =
      Right(BinaryFileSession(file))
