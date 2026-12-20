package org.xast.xide.ui.app

import java.awt.{Color, Dimension, Insets}
import javax.swing.{JDialog, JFrame, UIManager, WindowConstants}

import scala.swing.{BorderPanel, Button, Component, Frame, Menu, MenuBar, Orientation, SplitPane, Swing}

import org.xast.xide.core.utils.{LucideIcon, discard}
import org.xast.xide.ui.utils.XideStyle

final class XideWindow(
   editorArea: Component,
   toolStrip: ToolStrip,
   bottomTabs: BottomTabs,
   menus: XideWindow.Menus,
   onClose: () => Unit,
   toggleBottomPanel: () => Unit,
) extends Frame:

   private val style = XideStyle.getCurrent()
   private val borderColor = style.shiftAccent(-0.25f)
   private val sideBar = new BorderPanel
   private var sideBarWidth = XideStyle.sideBarWidth
   private var bottomHeight = XideStyle.bottomBarHeight

   private val verticalSplit = new SplitPane(Orientation.Horizontal, editorArea, bottomTabs):
      resizeWeight     = 0.2
      continuousLayout = false
      border           = Swing.MatteBorder(0, 1, 0, 0, borderColor)

   private val dividerSize = verticalSplit.dividerSize

   private val horizontalSplit = new SplitPane(Orientation.Vertical, sideBar, verticalSplit):
      resizeWeight     = 0.75
      continuousLayout = false
      dividerLocation  = 0

   private val barMenus = List(menus.file, menus.edit, menus.view, menus.plugins, CommandMenus.menu("Help"))

   private val bottomButton = XideWindow.titleButton(LucideIcon.PanelBottom, "Toggle the bottom panel (Ctrl+J)")
   bottomButton.reactions += { case scala.swing.event.ButtonClicked(_) => toggleBottomPanel() }

   private val barButtons = List(
      bottomButton,
      XideWindow.titleButton(LucideIcon.Hammer, "Build application"),
      XideWindow.titleButton(LucideIcon.Play, "Run application", XideWindow.playColor),
      XideWindow.titleButton(LucideIcon.SunMoon, "Change theme"),
      XideWindow.titleButton(LucideIcon.EllipsisVertical, "More...", insets = Insets(8, 2, 8, 2)),
   )

   title     = "Xide"
   iconImage = style.favicon
   menuBar   = new MenuBar:
      font   = style.uiFont
      border = Swing.MatteBorder(0, 0, 1, 0, borderColor)

      contents ++= barMenus
      contents += Swing.HGlue
      contents ++= barButtons

   contents = new BorderPanel:
      layout(horizontalSplit) = BorderPanel.Position.Center
      layout(toolStrip)       = BorderPanel.Position.West

   size = style.windowSize
   centerOnScreen()
   peer.setDefaultCloseOperation(WindowConstants.DO_NOTHING_ON_CLOSE)

   override def closeOperation(): Unit = onClose()

   override def open(): Unit =
      super.open()

      Swing.onEDT:
         discard(peer.getRootPane.requestFocusInWindow())
         verticalSplit.dividerLocation = verticalSplit.size.height - bottomHeight

   def showBottomPanel(shown: Boolean): Unit =
      if shown != bottomTabs.visible then
         if !shown then
            bottomHeight = verticalSplit.size.height - verticalSplit.dividerLocation

         bottomTabs.visible        = shown
         verticalSplit.dividerSize = if shown then dividerSize else 0
         verticalSplit.revalidate()

         if shown then
            verticalSplit.dividerLocation = verticalSplit.size.height - bottomHeight

   def showSideBar(content: Option[Component]): Unit = content match
      case Some(component) =>
         sideBar.layout(component) = BorderPanel.Position.Center
         sideBar.revalidate()
         sideBar.repaint()

         if horizontalSplit.dividerLocation <= 1 then
            horizontalSplit.dividerLocation = sideBarWidth

         if horizontalSplit.dividerLocation < component.minimumSize.width then
            horizontalSplit.dividerLocation = component.minimumSize.width

      case None =>
         if horizontalSplit.dividerLocation > 1 then
            sideBarWidth = horizontalSplit.dividerLocation

         horizontalSplit.dividerLocation = 0

object XideWindow:

   final case class Menus(file: Menu, edit: Menu, view: Menu, plugins: Menu)

   private val playColor = Color(0x87e449)

   def setupLookAndFeel(): Unit =
      val style = XideStyle.getCurrent()

      JFrame.setDefaultLookAndFeelDecorated(true)
      JDialog.setDefaultLookAndFeelDecorated(true)
      discard(UIManager.put("defaultFont", style.uiFont))
      discard(UIManager.put("monospaced.font", style.codeFont))
      style.theme.setup()

      val defaults = List[(String, AnyRef)](
         "TitlePane.iconSize"           -> Dimension(XideStyle.iconSize, XideStyle.iconSize),
         "TitlePane.titleMargins"       -> Insets(12, 12, 12, 12),
         "TitlePane.font"               -> style.uiFont,
         "TabbedPane.tabHeight"         -> Integer.valueOf(36),
         "TabbedPane.tabInsets"         -> Insets(6, 14, 6, 14),
         "TabbedPane.showTabSeparators" -> java.lang.Boolean.TRUE,
         "Component.focusWidth"         -> Integer.valueOf(3),
         "Component.focusColor"         -> style.theme.focus,
         "FileChooser.font"             -> style.uiFont,
         "FileChooser.listFont"         -> style.uiFont,
         "FileChooser.textFont"         -> style.uiFont,
         "FileChooser.buttonFont"       -> style.uiFont,
         "FileChooser.labelFont"        -> style.uiFont,
         "PopupMenu.borderInsets"       -> Insets(6, 0, 6, 0),
      )

      defaults.foreach((key, value) => discard(UIManager.put(key, value)))

   private def titleButton(
      lucide: LucideIcon,
      hint: String,
      color: Color = Color.LIGHT_GRAY,
      insets: Insets = Insets(8, 8, 8, 8),
   ): Button =
      new Button:
         icon       = lucide.icon(XideStyle.iconSize, color)
         margin     = insets
         background = XideStyle.darken(UIManager.getColor("TitlePane.background"), 0.1f)
         tooltip    = hint
         focusable  = false
