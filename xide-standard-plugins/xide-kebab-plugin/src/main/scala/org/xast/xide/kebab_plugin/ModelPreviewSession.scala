package org.xast.xide.kebab_plugin

import java.nio.file.{Files, Path}

import scala.swing.Component
import scala.util.{Failure, Success}

import org.xast.kebab.embed.ModelPreview
import org.xast.xide.core.editor.{EditorError, Intent}
import org.xast.xide.plugin.{Claim, EditorHost, EditorProvider, EditorSession}

final class ModelPreviewSession(file: Path) extends EditorSession:

   private val panel = LoadingPanel(file)
   private var preview: Option[ModelPreview] = None
   private var closed = false

   override val component: Component = panel

   Loading.inBackground(ModelPreview.load(file)):
      case _ if closed => ()

      case Success(model) =>
         val opened = ModelPreview(model)
         preview = Some(opened)
         panel.show(Component.wrap(opened.component()))

      case Failure(error) =>
         panel.failed(error)

   override def dirty: Boolean = false

   override def handle(intent: Intent): Either[EditorError, Unit] = Right(())

   override def close(): Unit =
      closed = true
      preview.foreach(_.close())
      preview = None

object ModelPreviewProvider extends EditorProvider:

   override def claim(file: Path): Claim =
      val isModel = Option(file.getFileName).map(_.toString.toLowerCase).exists(name => name.endsWith(".glb") || name.endsWith(".gltf"))
      if isModel && Files.isRegularFile(file) then Claim.Preview else Claim.No

   override def open(file: Path, host: EditorHost): Either[EditorError, EditorSession] =
      Right(ModelPreviewSession(file))
