package org.xast.xide.terminal_plugin

import java.awt.{Color, Cursor, Font}
import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import javax.swing.UIManager

import scala.jdk.CollectionConverters.*
import scala.swing.{BorderPanel, Component, Swing}
import scala.swing.event.UIElementResized

import com.jediterm.core.Color as PaletteColor
import com.jediterm.core.util.TermSize
import com.jediterm.terminal.{ProcessTtyConnector, TerminalColor, TextStyle}
import com.jediterm.terminal.emulator.ColorPalette
import com.jediterm.terminal.ui.JediTermWidget
import com.jediterm.terminal.ui.settings.DefaultSettingsProvider
import com.pty4j.{PtyProcess, PtyProcessBuilder, WinSize}

import org.xast.xide.core.log.Log
import org.xast.xide.plugin.XideHost
import org.xast.xide.ui.utils.XideStyle

final class TerminalView(host: XideHost) extends BorderPanel:

   private val windows = System.getProperty("os.name").toLowerCase.contains("win")
   private var directory = host.workspace.directory

   startShell(directory).foreach: process =>
      val terminal = JediTermWidget(ThemedSettings())
      terminal.setCursor(Cursor.getPredefinedCursor(Cursor.TEXT_CURSOR))
      terminal.setTtyConnector(Connector(process))
      terminal.start()

      layout(Component.wrap(terminal)) = BorderPanel.Position.Center

      listenTo(this)
      reactions += { case UIElementResized(_) => fitSize(terminal, process) }

      val _ = host.onWorkspaceChanged: workspace =>
         if workspace.directory != directory then
            directory = workspace.directory
            directory.foreach(cd(process, _))

      Swing.onEDT(fitSize(terminal, process))

   private def command: List[String] =
      Some(TerminalSettings.shell.read(host.config).map(_.trim).filter(_.nonEmpty))
         .filter(_.nonEmpty)
         .getOrElse(if windows then List("cmd.exe") else List("/bin/bash", "-l"))

   private def startShell(directory: Option[Path]): Option[PtyProcess] =
      val builder = PtyProcessBuilder()
         .setCommand(command.toArray)
         .setEnvironment((sys.env + ("TERM" -> "xterm-256color")).asJava)
         .setInitialColumns(80)
         .setInitialRows(24)

      directory.filter(Files.isDirectory(_)).foreach(dir => builder.setDirectory(dir.toString))

      try Some(builder.start())
      catch
         case e: IOException =>
            Log.error("Cannot initialize terminal", e)
            None

   private def fitSize(terminal: JediTermWidget, process: PtyProcess): Unit =
      Option(terminal.getTerminalPanel.getTerminalSizeFromComponent)
         .filter(size => size.getColumns > 0 && size.getRows > 0)
         .filter(_ => process.isAlive)
         .foreach(size => process.setWinSize(WinSize(size.getColumns, size.getRows)))

   private def cd(process: PtyProcess, dir: Path): Unit =
      if process.isAlive && Files.isDirectory(dir) then
         val path = dir.toAbsolutePath.toString.replace("\\", "\\\\").replace("\"", "\\\"")
         val command =
            if windows then s"""cd /d "$path" && cls\r\n"""
            else s"""cd "$path" && clear\n"""

         try
            process.getOutputStream.write(command.getBytes(StandardCharsets.UTF_8))
            process.getOutputStream.flush()
         catch
            case e: IOException => Log.error("Cannot set terminal folder", e)

private final class Connector(process: PtyProcess) extends ProcessTtyConnector(process, StandardCharsets.UTF_8):

   override def getName: String = "Local Terminal"

   override def resize(size: TermSize): Unit =
      if process.isAlive then
         process.setWinSize(WinSize(size.getColumns, size.getRows))

private final class ThemedSettings extends DefaultSettingsProvider:

   override def getTerminalFont: Font = XideStyle.getCurrent().codeFont.deriveFont(17f)

   override def getTerminalFontSize: Float = 16f

   override def getTerminalColorPalette: ColorPalette = ThemedPalette()

   override def getDefaultForeground: TerminalColor =
      terminalColor(uiColor("TextArea.foreground", Color(200, 200, 200)))

   override def getDefaultBackground: TerminalColor =
      terminalColor(uiColor("TextArea.background", Color(40, 40, 40)))

   override def getDefaultStyle: TextStyle = TextStyle(getDefaultForeground, getDefaultBackground)

   override def getSelectionColor: TextStyle = TextStyle(
      terminalColor(uiColor("TextArea.selectionForeground", Color.WHITE)),
      terminalColor(uiColor("TextArea.selectionBackground", Color(80, 120, 200))),
   )

   private def terminalColor(color: Color): TerminalColor =
      TerminalColor(color.getRed, color.getGreen, color.getBlue)

private final class ThemedPalette extends ColorPalette:

   private val foreground = paletteColor(uiColor("TextArea.foreground", Color.WHITE))
   private val background = paletteColor(uiColor("TextArea.background", Color(40, 40, 40)))

   override protected def getForegroundByColorIndex(index: Int): PaletteColor =
      ThemedPalette.colors.lift(index).getOrElse(foreground)

   override protected def getBackgroundByColorIndex(index: Int): PaletteColor =
      ThemedPalette.colors.lift(index).getOrElse(background)

   private def paletteColor(color: Color): PaletteColor =
      PaletteColor(color.getRed, color.getGreen, color.getBlue)

private object ThemedPalette:

   private val ansi = Vector(
      (0, 0, 0), (205, 49, 49), (13, 188, 121), (229, 229, 16),
      (36, 114, 200), (188, 63, 188), (17, 168, 205), (229, 229, 229),
      (102, 102, 102), (241, 76, 76), (35, 209, 139), (245, 245, 67),
      (59, 142, 234), (214, 112, 214), (41, 184, 219), (229, 229, 229),
   )

   private val cube = for
      r <- 0 until 6
      g <- 0 until 6
      b <- 0 until 6
   yield (r * 51, g * 51, b * 51)

   private val grays = (0 until 24).map(i => (8 + i * 10, 8 + i * 10, 8 + i * 10))

   val colors: Vector[PaletteColor] = (ansi ++ cube ++ grays).map((r, g, b) => PaletteColor(r, g, b))

private def uiColor(key: String, fallback: Color): Color =
   Option(UIManager.getColor(key)).getOrElse(fallback)
