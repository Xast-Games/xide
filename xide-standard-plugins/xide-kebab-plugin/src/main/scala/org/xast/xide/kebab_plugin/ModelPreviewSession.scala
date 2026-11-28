package org.xast.xide.kebab_plugin

import java.nio.file.{Files, Path}

import scala.concurrent.{ExecutionContext, Future}
import scala.swing.{BorderPanel, Component, Swing}
import scala.util.{Failure, Success, Try}

import org.xast.kebab.embed.ModelPreview
import org.xast.kebab.scene.resolve.ModelResult.ResolvedModel
import org.xast.xide.core.editor.{EditorError, Intent}
import org.xast.xide.core.log.Log
import org.xast.xide.plugin.{Claim, EditorHost, EditorProvider, EditorSession}
import org.xast.xide.ui.components.CenteredLabel

final class ModelPreviewSession(file: Path) extends EditorSession:

   private val panel = new BorderPanel
   private var preview: Option[ModelPreview] = None
   private var closed = false

   override val component: Component = panel

   show(CenteredLabel(s"Loading ${ModelPreviewSession.escape(file.getFileName.toString)}…", 360, 16f))

   Future(ModelPreview.load(file))(using ExecutionContext.global)
      .onComplete(result => Swing.onEDT(loaded(result)))(using ExecutionContext.global)

   override def dirty: Boolean = false

   override def handle(intent: Intent): Either[EditorError, Unit] = Right(())

   override def close(): Unit =
      closed = true
      preview.foreach(_.close())
      preview = None

   private def loaded(result: Try[ResolvedModel]): Unit =
      if !closed then result match
         case Success(model) =>
            val opened = ModelPreview(model)
            preview = Some(opened)
            show(Component.wrap(opened.component()))

         case Failure(e) =>
            Log.error(s"Cannot open `$file`", e)
            show(CenteredLabel(s"Cannot open ${ModelPreviewSession.escape(file.getFileName.toString)}: ${ModelPreviewSession.escape(e.getMessage)}", 480, 16f))

   private def show(content: Component): Unit =
      panel.layout(content) = BorderPanel.Position.Center
      panel.revalidate()
      panel.repaint()

object ModelPreviewSession:

   private def escape(text: String): String =
      text.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")

object ModelPreviewProvider extends EditorProvider:

   override def claim(file: Path): Claim =
      val isModel = Option(file.getFileName).exists(_.toString.toLowerCase.endsWith(".glb"))
      if isModel && Files.isRegularFile(file) then Claim.Preview else Claim.No

   override def open(file: Path, host: EditorHost): Either[EditorError, EditorSession] =
      Right(ModelPreviewSession(file))
