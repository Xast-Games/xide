package org.xast.xide.kebab_plugin

import scala.swing.BorderPanel

import org.xast.xide.plugin.{ActiveEditor, XideHost}
import org.xast.xide.ui.components.CenteredLabel
import org.xast.xide.core.utils.discard

final class OutlinerPanel(host: XideHost) extends BorderPanel:

   private val empty = CenteredLabel("Open a scene first", 100, 18f)

   show(host.activeEditor)
   discard(host.onActiveEditorChanged(show))

   private def show(active: Option[ActiveEditor]): Unit =
      val content = active.map(_.session).collect { case scene: SceneSession => scene.outliner }.getOrElse(empty)

      layout(content) = BorderPanel.Position.Center
      revalidate()
      repaint()
