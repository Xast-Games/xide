package org.xast.xide.folder_tree_plugin

import java.io.File
import java.nio.file.{FileSystems, Path, PathMatcher}

import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

import org.xast.xide.ui.components.Tree

final class FolderTreeModel(rootDir: File, private var hidden: List[String] = Nil) extends Tree.Model[FileNode]:

   override val root: FileNode = FileNode(rootDir, None)

   private var matchers = compile(hidden)

   def hide(names: List[String]): Unit =
      if names != hidden then
         hidden = names
         matchers = compile(names)
         refreshLoaded(root)

   override def children(node: FileNode): Seq[FileNode] =
      node.children.getOrElse:
         val loaded =
            if node.file.isDirectory then listSorted(node.file).map(FileNode(_, Some(node)))
            else Vector.empty

         node.children = Some(loaded)
         loaded

   override def isLeaf(node: FileNode): Boolean = !node.file.isDirectory

   override def parent(node: FileNode): Option[FileNode] = node.parent

   def refreshDirectory(directory: Path): Unit =
      find(directory).foreach(refresh)

   private def refresh(node: FileNode): Unit =
      if node.file.isDirectory then
         val existing = node.children.getOrElse(Vector.empty).map(child => child.file -> child).toMap

         node.children = Some(listSorted(node.file).map(file => existing.getOrElse(file, FileNode(file, Some(node)))))
         changed(node)

   private def refreshLoaded(node: FileNode): Unit =
      if node.children.isDefined then
         refresh(node)
         node.children.getOrElse(Vector.empty).foreach(refreshLoaded)

   private def compile(globs: List[String]): List[PathMatcher] =
      globs.map(_.trim).filter(_.nonEmpty).flatMap: glob =>
         try Some(FileSystems.getDefault.getPathMatcher(s"glob:$glob"))
         catch case NonFatal(_) => None

   private def visible(file: File): Boolean =
      val name = Path.of(file.getName)
      !matchers.exists(_.matches(name))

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

   private def listSorted(dir: File): Vector[File] =
      Option(dir.listFiles).fold(Vector.empty)(_.toVector).filter(visible).sortBy(file => (file.isFile, file.getName.toLowerCase))

final class FileNode(val file: File, val parent: Option[FileNode]):

   var children: Option[Vector[FileNode]] = None

   def isRoot: Boolean = parent.isEmpty

   override def toString: String =
      if isRoot then s"<html><b>${file.getName.toUpperCase}</b></html>"
      else file.getName
