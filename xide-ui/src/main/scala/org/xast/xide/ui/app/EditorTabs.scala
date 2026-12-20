package org.xast.xide.ui.app

import java.awt.Color
import java.awt.event.{MouseAdapter, MouseEvent}
import javax.swing.SwingUtilities

import scala.swing.{Button, Component, FlowPanel, Label, Swing, TabbedPane}

import org.xast.xide.core.app.{AppModel, AppEvent, Tab, TabId}
import org.xast.xide.core.utils.LucideIcon
import org.xast.xide.ui.utils.XideStyle

final class EditorTabs(sessions: EditorSessions, dispatch: AppEvent => Unit) extends TabbedPane:

   private var shown: Vector[TabId] = Vector.empty
   private var titles: Map[TabId, TabTitle] = Map.empty
   private var rendering: Boolean = false
   private var dragged: Option[TabId] = None

   font = XideStyle.getCurrent().uiFont

   peer.addChangeListener(_ =>
      if !rendering then
         shown.lift(peer.getSelectedIndex).foreach(id => dispatch(AppEvent.TabSelected(id)))
   )

   private val dragging = new MouseAdapter:
      override def mousePressed(e: MouseEvent): Unit =
         dragged = Option.when(SwingUtilities.isLeftMouseButton(e))(shown.lift(peer.indexAtLocation(e.getX, e.getY))).flatten

      override def mouseDragged(e: MouseEvent): Unit =
         dragged.foreach(drag(_, e.getX))

      override def mouseReleased(e: MouseEvent): Unit =
         dragged = None

   peer.addMouseListener(dragging)
   peer.addMouseMotionListener(dragging)

   def render(prev: AppModel, next: AppModel): Unit =
      if prev.tabs != next.tabs || prev.active != next.active then
         rendering = true

         try
            removeClosed(next)
            reorder(next)
            addOpened(next)
            next.tabs.foreach(tab => titles.get(tab.id).foreach(_.show(tab)))
            select(next)
         finally
            rendering = false

   private def removeClosed(next: AppModel): Unit =
      val ids = next.tabs.map(_.id).toSet

      shown.zipWithIndex.reverse.foreach: (id, index) =>
         if !ids.contains(id) then
            peer.removeTabAt(index)
            titles -= id

      shown = shown.filter(ids.contains)

   private def drag(id: TabId, x: Int): Unit =
      val from = shown.indexOf(id)

      if from >= 0 then
         val bounds = peer.getBoundsAt(from)
         val over = peer.indexAtLocation(x, bounds.y + bounds.height / 2)

         if over >= 0 && over != from then
            val target = peer.getBoundsAt(over)
            val passed =
               if over < from then x < target.x + bounds.width
               else x > target.x + target.width - bounds.width

            if passed then dispatch(AppEvent.TabMoved(id, over))

   private def reorder(next: AppModel): Unit =
      val order = next.tabs.map(_.id).filter(shown.contains)

      if order != shown then
         val kept = next.active.filter(order.contains)
         val keptAt = kept.fold(order.size)(order.indexOf)

         order.take(keptAt).zipWithIndex.foreach((id, index) => move(id, index))
         kept.foreach: active =>
            while shown.indexOf(active) > keptAt do move(shown(keptAt), shown.size - 1)

         order.zipWithIndex.drop(keptAt + 1).foreach((id, index) => move(id, index))

   private def move(id: TabId, to: Int): Unit =
      val from = shown.indexOf(id)

      if from != to then
         val content = peer.getComponentAt(from)
         val title = peer.getTabComponentAt(from)
         val text = peer.getTitleAt(from)
         val tip = peer.getToolTipTextAt(from)

         peer.removeTabAt(from)
         peer.insertTab(text, null, content, tip, to)
         peer.setTabComponentAt(to, title)
         shown = shown.patch(from, Nil, 1).patch(to, Seq(id), 0)

   private def addOpened(next: AppModel): Unit =
      next.tabs.zipWithIndex.foreach: (tab, index) =>
         if !shown.lift(index).contains(tab.id) then
            val content = sessions.get(tab.id).fold(new Label("The editor is not available"): Component)(_.component)
            val title = TabTitle(() => dispatch(AppEvent.CloseTab(tab.id)))

            peer.insertTab(tab.file.getFileName.toString, null, content.peer, tab.file.toString, index)
            peer.setTabComponentAt(index, title.peer)
            shown = shown.patch(index, Seq(tab.id), 0)
            titles += tab.id -> title

   private def select(next: AppModel): Unit =
      val index = next.active.fold(-1)(shown.indexOf)

      if peer.getSelectedIndex != index then
         peer.setSelectedIndex(index)

private final class TabTitle(onClose: () => Unit) extends FlowPanel(FlowPanel.Alignment.Left)():

   private val style = XideStyle.getCurrent()
   private val label = new Label()
   private val close = Button("")(onClose())

   opaque = false
   hGap = 0
   vGap = 0
   label.font = style.uiFont
   close.icon = LucideIcon.X.icon(12, if style.isDarkTheme then Color.WHITE else Color.BLACK)

   contents += label
   contents += Swing.HStrut(6)
   contents += close

   def show(tab: Tab): Unit =
      val text = tab.file.getFileName.toString + (if tab.dirty then "*" else "")

      if label.text != text then
         label.text = text
