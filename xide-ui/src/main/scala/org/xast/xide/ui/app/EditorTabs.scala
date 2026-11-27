package org.xast.xide.ui.app

import java.awt.Color

import scala.swing.{Button, Component, FlowPanel, Label, Swing, TabbedPane}

import org.xast.xide.core.app.{AppModel, AppEvent, Tab, TabId}
import org.xast.xide.core.utils.LucideIcon
import org.xast.xide.ui.utils.XideStyle

final class EditorTabs(sessions: EditorSessions, dispatch: AppEvent => Unit) extends TabbedPane:

   private var shown: Vector[TabId] = Vector.empty
   private var titles: Map[TabId, TabTitle] = Map.empty
   private var rendering: Boolean = false

   font = XideStyle.getCurrent().uiFont

   peer.addChangeListener(_ =>
      if !rendering then
         shown.lift(peer.getSelectedIndex).foreach(id => dispatch(AppEvent.TabSelected(id)))
   )

   def render(prev: AppModel, next: AppModel): Unit =
      if prev.tabs != next.tabs || prev.active != next.active then
         rendering = true

         try
            removeClosed(next)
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
