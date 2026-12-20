package org.xast.xide.ui.components

import java.awt.Point
import javax.swing.JTree
import javax.swing.event.{TreeExpansionEvent, TreeExpansionListener, TreeModelEvent, TreeModelListener}
import javax.swing.plaf.TreeUI
import javax.swing.tree.{TreeCellRenderer, TreeModel, TreePath}

import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.swing.Component
import scala.swing.event.ComponentEvent

class Tree[A <: AnyRef](val model: Tree.Model[A]) extends Component:

   private lazy val adapter = Tree.ModelAdapter(model)

   override lazy val peer: JTree = new JTree(adapter) with SuperMixin

   private var cellRenderer: Option[Tree.Renderer[A]] = None

   model.onChanged: node =>
      val path = adapter.pathTo(node)
      val expanded = Option(peer.getExpandedDescendants(path)).fold(List.empty[TreePath])(_.asScala.toList)
      val selected = Option(peer.getSelectionPaths).fold(List.empty[TreePath])(_.toList)

      adapter.structureChanged(path)

      expanded.filter(exists).foreach(peer.expandPath)
      peer.setSelectionPaths(selected.filter(exists).toArray)

   peer.addTreeExpansionListener(new TreeExpansionListener:
      override def treeExpanded(e: TreeExpansionEvent): Unit =
         nodeOf(e.getPath).foreach(node => publish(Tree.Expanded(Tree.this, node)))

      override def treeCollapsed(e: TreeExpansionEvent): Unit =
         nodeOf(e.getPath).foreach(node => publish(Tree.Collapsed(Tree.this, node)))
   )

   def rootVisible: Boolean = peer.isRootVisible
   def rootVisible_=(visible: Boolean): Unit = peer.setRootVisible(visible)

   def rowHeight: Int = peer.getRowHeight
   def rowHeight_=(height: Int): Unit = peer.setRowHeight(height)

   def ui: TreeUI = peer.getUI
   def ui_=(ui: TreeUI): Unit = peer.setUI(ui)

   def renderer: Option[Tree.Renderer[A]] = cellRenderer
   def renderer_=(renderer: Tree.Renderer[A]): Unit =
      cellRenderer = Some(renderer)
      peer.setCellRenderer(Tree.RendererAdapter(this, renderer))

   def rowAt(point: Point): Option[Int] =
      Some(peer.getRowForLocation(point.x, point.y)).filter(_ >= 0)

   def nodeAt(point: Point): Option[A] =
      nodeOf(peer.getPathForLocation(point.x, point.y))

   private def nodeOf(path: TreePath): Option[A] =
      Option(path).map(_.getLastPathComponent.asInstanceOf[A])

   private def exists(path: TreePath): Boolean =
      path.getPath.toList.map(_.asInstanceOf[A]).sliding(2).forall:
         case List(parent, child) => model.children(parent).exists(_ eq child)
         case _                   => true

object Tree:

   trait Model[A]:
      def root: A
      def children(node: A): Seq[A]
      def isLeaf(node: A): Boolean
      def parent(node: A): Option[A]

      private val listeners = mutable.ListBuffer.empty[A => Unit]

      def onChanged(listener: A => Unit): Unit = listeners += listener

      protected def changed(node: A): Unit = listeners.foreach(_(node))

   trait Renderer[A <: AnyRef]:
      def componentFor(tree: Tree[A], node: A, cell: Cell): Component

   final case class Cell(row: Int, selected: Boolean, expanded: Boolean, leaf: Boolean, focused: Boolean)

   final case class Expanded[A <: AnyRef](source: Tree[A], node: A) extends ComponentEvent
   final case class Collapsed[A <: AnyRef](source: Tree[A], node: A) extends ComponentEvent

   private final class ModelAdapter[A <: AnyRef](model: Model[A]) extends TreeModel:

      private val listeners = mutable.ListBuffer.empty[TreeModelListener]

      def pathTo(node: A): TreePath =
         TreePath(pathOf(node).toArray[AnyRef])

      def structureChanged(path: TreePath): Unit =
         val event = TreeModelEvent(this, path)
         listeners.foreach(_.treeStructureChanged(event))

      override def getRoot: AnyRef = model.root

      override def getChild(parent: Any, index: Int): AnyRef = model.children(nodeOf(parent))(index)

      override def getChildCount(parent: Any): Int = model.children(nodeOf(parent)).size

      override def isLeaf(node: Any): Boolean = model.isLeaf(nodeOf(node))

      override def getIndexOfChild(parent: Any, child: Any): Int =
         model.children(nodeOf(parent)).indexOf(child)

      override def valueForPathChanged(path: TreePath, newValue: Any): Unit = ()

      override def addTreeModelListener(listener: TreeModelListener): Unit = listeners += listener

      override def removeTreeModelListener(listener: TreeModelListener): Unit = listeners -= listener

      private def pathOf(node: A): List[A] =
         model.parent(node).fold(List(node))(parent => pathOf(parent) :+ node)

      private def nodeOf(value: Any): A = value.asInstanceOf[A]

   private final class RendererAdapter[A <: AnyRef](tree: Tree[A], renderer: Renderer[A]) extends TreeCellRenderer:

      override def getTreeCellRendererComponent(
         jtree: JTree,
         value: Any,
         selected: Boolean,
         expanded: Boolean,
         leaf: Boolean,
         row: Int,
         focused: Boolean,
      ): java.awt.Component =
         renderer.componentFor(tree, value.asInstanceOf[A], Cell(row, selected, expanded, leaf, focused)).peer
