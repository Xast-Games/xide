package org.xast.xide.folder_tree_plugin

import java.awt.{Color, Graphics2D, RenderingHints}
import java.io.File
import java.nio.file.Path
import javax.swing.UIManager
import javax.swing.plaf.basic.BasicTreeUI

import scala.swing.{Component, Label, Swing}
import scala.swing.event.{ComponentEvent, MouseClicked, MouseExited, MouseMoved}

import org.xast.xide.core.Workspace
import org.xast.xide.core.diagnostic.Severity
import org.xast.xide.ui.components.Tree
import org.xast.xide.ui.editor.EditorRenderer
import org.xast.xide.ui.utils.{FileIconProvider, XideStyle}

final class FolderTree(model: FolderTreeModel) extends Tree(model):

   private var hoveredRow: Option[Int] = None
   private var marks: Map[Path, Severity] = Map.empty

   rootVisible = true
   font        = XideStyle.getCurrent().uiFont
   renderer    = Renderer()
   rowHeight   = 28
   opaque      = false
   background  = Color(0, 0, 0, 0)
   ui          = BasicTreeUI()

   listenTo(mouse.clicks, mouse.moves)

   reactions += {
      case e: MouseMoved =>
         hover(rowAt(e.point))

      case _: MouseExited =>
         hover(None)

      case e: MouseClicked if e.clicks == 2 =>
         nodeAt(e.point).map(_.file).filter(_.isFile).foreach(file => publish(FolderTree.Opened(this, file)))
   }

   def mark(found: Map[Path, Severity]): Unit =
      if found != marks then
         marks = found
         repaint()

   private def hover(row: Option[Int]): Unit =
      if row != hoveredRow then
         hoveredRow = row
         repaint()

   private final class Renderer extends Label, Tree.Renderer[FileNode]:

      private var fill: Option[Color] = None

      border = Swing.EmptyBorder(4, 8, 4, 8)
      opaque = false

      override def componentFor(tree: Tree[FileNode], node: FileNode, cell: Tree.Cell): Component =
         val style = XideStyle.getCurrent()

         fill =
            if cell.selected then Some(style.shiftAccent(-0.4f))
            else if hoveredRow.contains(cell.row) then Some(style.shiftAccent(-0.2f))
            else None

         font       = tree.font
         foreground = marks.get(Workspace.normalize(node.file.toPath)) match
            case Some(severity) if !cell.selected => EditorRenderer.severityColor(severity)
            case _ => UIManager.getColor(if cell.selected then "Tree.selectionForeground" else "Tree.textForeground")
         text       = if node.isRoot then node.toString else " " + node.toString
         icon       = if node.isRoot then null else FileIconProvider.getIconForFile(node.file).icon(FolderTree.iconSize, FolderTree.iconColor)
         this

      override protected def paintComponent(g: Graphics2D): Unit =
         g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)

         fill.foreach: color =>
            g.setColor(color)
            g.fillRoundRect(0, 0, size.width, size.height, 12, 12)

         super.paintComponent(g)

object FolderTree:

   final case class Opened(source: FolderTree, file: File) extends ComponentEvent

   private val iconSize = 16
   private val iconColor = Color(200, 200, 200)
