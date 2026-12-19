package org.xast.xide.kebab_plugin

import java.nio.file.{Files, Path}

import scala.swing.Component
import scala.util.{Failure, Success}
import scala.util.control.NonFatal

import org.xast.kebab.embed.KebabSession
import org.xast.xide.core.editor.{EditorError, Intent}
import org.xast.xide.plugin.{Claim, EditorHost, EditorProvider, EditorSession}

final class SceneSession(file: Path, host: EditorHost) extends EditorSession:

   private val panel = LoadingPanel(file)
   private val outlinerPanel = LoadingPanel(file)
   private val inspectorPanel = LoadingPanel(file)
   private var scene: Option[KebabSession] = None
   private var closed = false

   override val component: Component = panel

   val outliner: Component = outlinerPanel

   val inspector: Component = inspectorPanel

   override def panels: List[Component] = List(outliner, inspector)

   def loaded: Option[KebabSession] = scene

   private val kebabHost = new KebabSession.Host:
      override def dirtyChanged(dirty: Boolean): Unit = host.dirtyChanged(dirty)
      override def openScene(scene: Path): Unit = host.openFile(scene)

   Loading.inBackground(KebabSession.load(file)):
      case _ if closed => ()

      case Success(loaded) =>
         val opened = KebabSession.open(loaded, kebabHost)
         scene = Some(opened)
         panel.show(Component.wrap(opened.component()))
         outlinerPanel.show(Component.wrap(opened.outliner()))
         inspectorPanel.show(Component.wrap(opened.inspector()))

      case Failure(error) =>
         panel.failed(error)
         outlinerPanel.showError(error)
         inspectorPanel.showError(error)

   override def dirty: Boolean = scene.exists(_.isDirty)

   override def handle(intent: Intent): Either[EditorError, Unit] = scene match
      case None => Right(())

      case Some(scene) => intent match
         case Intent.Save =>
            try Right(scene.save())
            catch
               case NonFatal(e) => Left(EditorError(Option(e.getMessage).getOrElse(e.toString)))

         case Intent.Undo      => Right(scene.undo())
         case Intent.Redo      => Right(scene.redo())
         case Intent.Cut       => Right(scene.cut())
         case Intent.Copy      => Right(scene.copy())
         case Intent.Paste     => Right(scene.paste())
         case Intent.Delete    => Right(scene.delete())
         case Intent.SelectAll => Right(scene.selectAll())
         case Intent.GoToDefinition => Right(())
         case Intent.Complete => Right(())

   override def close(): Unit =
      closed = true
      scene.foreach(_.close())
      scene = None

object SceneProvider extends EditorProvider:

   override def claim(file: Path): Claim =
      val isGltf = Option(file.getFileName).exists(_.toString.toLowerCase.endsWith(".gltf"))
      if isGltf && Files.isRegularFile(file) && KebabSession.isScene(file) then Claim.Edit else Claim.No

   override def open(file: Path, host: EditorHost): Either[EditorError, EditorSession] =
      Right(SceneSession(file, host))
