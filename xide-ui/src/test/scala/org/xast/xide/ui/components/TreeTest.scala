package org.xast.xide.ui.components

import javax.swing.event.{TreeModelEvent, TreeModelListener}

import scala.collection.mutable
import scala.swing.Reactor

class TreeTest extends munit.FunSuite:

   private final class Node(val name: String, val parent: Option[Node]):
      var children: Vector[Node] = Vector.empty
      override def toString: String = name

   private final class Nodes extends Tree.Model[Node]:
      val root: Node = Node("root", None)
      val dir: Node = Node("dir", Some(root))
      root.children = Vector(dir, Node("file", Some(root)))

      override def children(node: Node): Seq[Node] = node.children
      override def isLeaf(node: Node): Boolean = node.children.isEmpty && node != dir
      override def parent(node: Node): Option[Node] = node.parent

      def add(node: Node, name: String): Unit =
         node.children = node.children :+ Node(name, Some(node))
         changed(node)

   test("the JTree sees the nodes of the model"):
      val model = Nodes()
      val jtree = Tree(model).peer.getModel

      assertEquals(jtree.getRoot, model.root)
      assertEquals(jtree.getChildCount(model.root), 2)
      assertEquals(jtree.getChild(model.root, 0), model.dir)
      assertEquals(jtree.getIndexOfChild(model.root, model.dir), 0)
      assert(!jtree.isLeaf(model.dir))

   test("a changed node reaches the JTree with its path from the root"):
      val model = Nodes()
      val paths = mutable.ListBuffer.empty[List[AnyRef]]

      Tree(model).peer.getModel.addTreeModelListener(new TreeModelListener:
         override def treeStructureChanged(e: TreeModelEvent): Unit = paths += e.getPath.toList
         override def treeNodesChanged(e: TreeModelEvent): Unit = ()
         override def treeNodesInserted(e: TreeModelEvent): Unit = ()
         override def treeNodesRemoved(e: TreeModelEvent): Unit = ()
      )

      model.add(model.dir, "new")

      assertEquals(paths.toList, List(List(model.root, model.dir)))

   test("expanding and collapsing a node publishes events with that node"):
      val model = Nodes()
      val tree = Tree(model)
      val heard = mutable.ListBuffer.empty[String]

      val reactor = new Reactor:
         listenTo(tree)
         reactions += {
            case Tree.Expanded(_, node: Node)  => heard += s"expanded $node"
            case Tree.Collapsed(_, node: Node) => heard += s"collapsed $node"
         }

      model.add(model.dir, "inner")
      tree.peer.expandRow(1)
      tree.peer.collapseRow(1)

      assertEquals(heard.toList, List("expanded dir", "collapsed dir"))
