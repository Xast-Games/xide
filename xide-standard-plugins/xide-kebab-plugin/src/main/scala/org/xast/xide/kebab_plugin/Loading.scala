package org.xast.xide.kebab_plugin

import java.nio.file.Path

import scala.concurrent.{ExecutionContext, Future}
import scala.swing.{BorderPanel, Component, Swing}
import scala.util.Try

import org.xast.kebab.embed.Embedding
import org.xast.xide.core.log.Log
import org.xast.xide.ui.components.CenteredLabel

final class LoadingPanel(file: Path) extends BorderPanel:

   private val name = Loading.escape(file.getFileName.toString)

   show(CenteredLabel(s"Loading $name…", 360, 16f))

   def show(content: Component): Unit =
      layout(content) = BorderPanel.Position.Center
      revalidate()
      repaint()

   def failed(error: Throwable): Unit =
      Log.error(s"Cannot open `$file`", error)
      showError(error)

   def showError(error: Throwable): Unit =
      show(CenteredLabel(s"Cannot open $name: ${Loading.escape(String.valueOf(error.getMessage))}", 480, 16f))

object Loading:

   def inBackground[A](work: => A)(done: Try[A] => Unit): Unit =
      given ExecutionContext = ExecutionContext.global

      Future:
         Embedding.prepare()
         work
      .onComplete(result => Swing.onEDT(done(result)))

   def escape(text: String): String =
      text.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")
