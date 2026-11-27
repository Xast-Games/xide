package org.xast.xide.folder_tree_plugin

import java.awt.{Color, Graphics, Graphics2D, RenderingHints}
import java.awt.event.MouseEvent
import java.io.File
import javax.swing.{BorderFactory, JTree}
import javax.swing.event.{MouseInputAdapter, TreeExpansionEvent, TreeExpansionListener}
import javax.swing.plaf.basic.BasicTreeUI
import javax.swing.tree.{DefaultTreeCellRenderer, TreePath}

import org.xast.xide.ui.utils.{FileIconProvider, XideStyle}

final class FolderTree(
   model: FolderTreeModel,
   open: File => Unit,
   expanded: File => Unit,
) extends JTree(model):

   private var hoveredRow = -1

   setRootVisible(true)
   setFont(XideStyle.getCurrent.uiFont)
   setCellRenderer(Renderer())
   setRowHeight(28)
   setOpaque(false)
   setBackground(Color(0, 0, 0, 0))
   setUI(BasicTreeUI())

   private val mouse = new MouseInputAdapter:
      override def mouseMoved(e: MouseEvent): Unit = hover(getRowForLocation(e.getX, e.getY))
      override def mouseExited(e: MouseEvent): Unit = hover(-1)

      override def mouseClicked(e: MouseEvent): Unit =
         if e.getClickCount == 2 then
            fileAt(getPathForLocation(e.getX, e.getY)).filter(_.isFile).foreach(open)

   addMouseListener(mouse)
   addMouseMotionListener(mouse)

   addTreeExpansionListener(new TreeExpansionListener:
      override def treeExpanded(e: TreeExpansionEvent): Unit =
         fileAt(e.getPath).filter(_.isDirectory).foreach(expanded)

      override def treeCollapsed(e: TreeExpansionEvent): Unit = ()
   )

   private def hover(row: Int): Unit =
      if row != hoveredRow then
         hoveredRow = row
         repaint()

   private def fileAt(path: TreePath): Option[File] =
      Option(path).map(_.getLastPathComponent).collect { case node: FileNode => node.file }

   private final class Renderer extends DefaultTreeCellRenderer:

      private var hovered = false

      override def getTreeCellRendererComponent(
         tree: JTree,
         value: Any,
         selected: Boolean,
         expanded: Boolean,
         leaf: Boolean,
         row: Int,
         hasFocus: Boolean,
      ): java.awt.Component =
         super.getTreeCellRendererComponent(tree, value, selected, expanded, leaf, row, hasFocus)

         hovered = row >= 0 && row == hoveredRow

         value match
            case node: FileNode if node.isRoot =>
               setText(node.toString)

            case node: FileNode =>
               setText(" " + node.toString)
               setIcon(FileIconProvider.getIconForFile(node.file).icon(FolderTree.iconSize, FolderTree.iconColor))

            case _ => ()

         setBorder(BorderFactory.createEmptyBorder(4, 8, 4, 8))
         setOpaque(false)
         this

      override protected def paintComponent(g: Graphics): Unit =
         val g2 = g.create().asInstanceOf[Graphics2D]
         g2.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)

         val style = XideStyle.getCurrent
         val fill =
            if selected then Some(style.shiftAccent(-0.4f))
            else if hovered then Some(style.shiftAccent(-0.2f))
            else None

         fill.foreach: color =>
            g2.setColor(color)
            g2.fillRoundRect(0, 0, getWidth, getHeight, 12, 12)

         super.paintComponent(g2)
         g2.dispose()

object FolderTree:
   private val iconSize = 16
   private val iconColor = Color(200, 200, 200)
