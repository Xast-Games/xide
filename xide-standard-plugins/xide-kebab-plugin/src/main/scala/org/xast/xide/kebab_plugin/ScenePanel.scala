package org.xast.xide.kebab_plugin

import scala.swing.{BorderPanel, Component}

import org.xast.xide.core.utils.discard
import org.xast.xide.plugin.{ActiveEditor, XideHost}
import org.xast.xide.ui.components.CenteredLabel

final class ScenePanel(host: XideHost, part: SceneSession => Component) extends BorderPanel:

   private val empty = CenteredLabel("Open a scene first", 100, 18f)

   show(host.activeEditor)
   discard(host.onActiveEditorChanged(show))

   private def show(active: Option[ActiveEditor]): Unit =
      val content = active
         .map(_.session)
         .collect { 
            case scene: SceneSession => part(scene) 
         }
         .getOrElse(empty)

      layout(content) = BorderPanel.Position.Center
      revalidate()
      repaint()
