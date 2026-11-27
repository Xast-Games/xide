package org.xast.xide.folder_tree_plugin

import java.io.File
import java.nio.file.Path

import scala.collection.mutable
import scala.jdk.CollectionConverters.*

import javax.swing.event.{TreeModelEvent, TreeModelListener}
import javax.swing.tree.{TreeModel, TreePath}

final class FolderTreeModel(rootDir: File) extends TreeModel:

   private val root = FileNode(rootDir, None)
   private val listeners = mutable.ListBuffer.empty[TreeModelListener]

   override def getRoot: AnyRef = root

   override def getChild(parent: Any, index: Int): AnyRef = children(nodeOf(parent))(index)

   override def getChildCount(parent: Any): Int = children(nodeOf(parent)).size

   override def isLeaf(node: Any): Boolean = !nodeOf(node).file.isDirectory

   override def getIndexOfChild(parent: Any, child: Any): Int =
      children(nodeOf(parent)).indexWhere(_.file == nodeOf(child).file)

   override def valueForPathChanged(path: TreePath, newValue: Any): Unit = ()

   override def addTreeModelListener(listener: TreeModelListener): Unit = listeners += listener

   override def removeTreeModelListener(listener: TreeModelListener): Unit = listeners -= listener

   def refreshDirectory(directory: Path): Unit =
      find(directory).foreach(refresh)

   private def refresh(node: FileNode): Unit =
      if node.file.isDirectory then
         val existing = node.children.getOrElse(Vector.empty).map(child => child.file -> child).toMap

         node.children = Some(listSorted(node.file).map(file => existing.getOrElse(file, FileNode(file, Some(node)))))

         val event = TreeModelEvent(this, pathOf(node).toArray[AnyRef])
         listeners.foreach(_.treeStructureChanged(event))

   private def find(directory: Path): Option[FileNode] =
      val rootPath = root.file.toPath.toAbsolutePath.normalize
      val target = directory.toAbsolutePath.normalize

      if !target.startsWith(rootPath) then None
      else
         val names = rootPath.relativize(target).iterator.asScala.map(_.toString).filter(_.nonEmpty)

         names.foldLeft(Option(root)): (current, name) =>
            current.flatMap: node =>
               childNamed(node, name).orElse:
                  refresh(node)
                  childNamed(node, name)

   private def childNamed(node: FileNode, name: String): Option[FileNode] =
      children(node).find(_.file.getName == name)

   private def children(node: FileNode): Vector[FileNode] =
      node.children.getOrElse:
         val loaded =
            if node.file.isDirectory then listSorted(node.file).map(FileNode(_, Some(node)))
            else Vector.empty

         node.children = Some(loaded)
         loaded

   private def pathOf(node: FileNode): List[FileNode] =
      node.parent.fold(List(node))(parent => pathOf(parent) :+ node)

   private def listSorted(dir: File): Vector[File] =
      Option(dir.listFiles).fold(Vector.empty)(_.toVector).sortBy(file => (file.isFile, file.getName.toLowerCase))

   private def nodeOf(value: Any): FileNode = value.asInstanceOf[FileNode]

final class FileNode(val file: File, val parent: Option[FileNode]):

   var children: Option[Vector[FileNode]] = None

   def isRoot: Boolean = parent.isEmpty

   override def toString: String =
      if isRoot then s"<html><b>${file.getName.toUpperCase}</b></html>"
      else file.getName
