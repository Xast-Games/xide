package org.xast.xide.folder_tree_plugin

import java.nio.file.Path

import scala.swing.{BorderPanel, Component, ScrollPane, Swing}

import org.xast.xide.plugin.XideHost
import org.xast.xide.ui.components.CenteredLabel

final class FolderTreePanel(host: XideHost) extends BorderPanel:

   private var directory: Option[Path] = None
   private var watcher: Option[DirectoryWatcher] = None

   show(host.workspace.directory)
   val _ = host.onWorkspaceChanged(workspace => if workspace.directory != directory then show(workspace.directory))

   private def show(dir: Option[Path]): Unit =
      watcher.foreach(_.close())
      directory = dir

      val content = dir match
         case Some(dir) =>
            val model = FolderTreeModel(dir.toFile)

            watcher = DirectoryWatcher.start(dir, changed => Swing.onEDT(changed.foreach(model.refreshDirectory)))

            FolderTree(
               model,
               open     = file => host.openFile(file.toPath),
               expanded = folder => watcher.foreach(_.register(folder.toPath)),
            )

         case None =>
            watcher = None
            CenteredLabel("No workspace opened", 100, 18f)

      val scroll = new ScrollPane(Component.wrap(content)):
         border = Swing.EmptyBorder(16, 12, 8, 8)

      layout(scroll) = BorderPanel.Position.Center
      revalidate()
      repaint()
