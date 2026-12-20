package org.xast.xide.folder_tree_plugin

import java.nio.file.Path

import scala.swing.{BorderPanel, ScrollPane, Swing}

import org.xast.xide.plugin.XideHost
import org.xast.xide.ui.components.{CenteredLabel, Tree}

final class FolderTreePanel(host: XideHost) extends BorderPanel:

   private var directory: Option[Path] = None
   private var watcher: Option[DirectoryWatcher] = None
   private var tree: Option[FolderTree] = None
   private var model: Option[FolderTreeModel] = None

   reactions += {
      case FolderTree.Opened(_, file) => 
         host.openFile(file.toPath)

      case Tree.Expanded(_, node: FileNode) => 
         watcher.foreach(_.register(node.file.toPath))
   }

   show(host.workspace.directory)
   
   val _ = host.onWorkspaceChanged(workspace => 
      if workspace.directory != directory then 
         show(workspace.directory)
   )

   val _ = host.onProblemsChanged(problems => tree.foreach(_.mark(problems.marks)))

   val _ = host.onConfigChanged(config => model.foreach(_.hide(FolderTreeSettings.hidden.read(config))))

   private def show(dir: Option[Path]): Unit =
      watcher.foreach(_.close())
      tree.foreach(deafTo(_))
      directory = dir

      val models = dir.map(dir => dir -> FolderTreeModel(dir.toFile, FolderTreeSettings.hidden.read(host.config)))
      model = models.map(_._2)

      watcher = models.flatMap: (dir, model) =>
         DirectoryWatcher.start(dir, changed => Swing.onEDT(changed.foreach(model.refreshDirectory)))

      tree = models.map((_, model) => FolderTree(model))
      tree.foreach(_.mark(host.problems.marks))
      tree.foreach(listenTo(_))

      val content = tree.getOrElse(CenteredLabel("No workspace opened", 100, 18f))
      val scroll = new ScrollPane(content):
         border = Swing.EmptyBorder(16, 12, 8, 8)

      layout(scroll) = BorderPanel.Position.Center
      revalidate()
      repaint()
