package org.xast.xide.ui.app

import java.awt.{BorderLayout, Color, Dimension, Insets}
import java.awt.event.{WindowAdapter, WindowEvent}
import javax.swing.{BorderFactory, Box, JDialog, JFrame, JMenu, JSplitPane, SwingUtilities, UIManager, WindowConstants}

import scala.swing.{BorderPanel, Component}

import com.formdev.flatlaf.intellijthemes.materialthemeuilite.FlatMTGitHubDarkIJTheme

import org.xast.xide.core.utils.{LucideIcon, discard}
import org.xast.xide.ui.components.menu.{MenuBar, MenuButton, MenuItem}
import org.xast.xide.ui.utils.XideStyle

final class XideWindow(
   editorArea: Component,
   toolStrip: ToolStrip,
   bottomTabs: BottomTabs,
   menus: XideWindow.Menus,
   onClose: () => Unit,
):

   val frame: JFrame = new JFrame("Xide")

   private val style = XideStyle.getCurrent()
   private val sideBar = new BorderPanel
   private val menuBar = new MenuBar(frame)
   private val verticalSplit = new JSplitPane(JSplitPane.VERTICAL_SPLIT, editorArea.peer, bottomTabs.peer)
   private val horizontalSplit = new JSplitPane(JSplitPane.HORIZONTAL_SPLIT, sideBar.peer, verticalSplit)
   private var sideBarWidth: Int = XideStyle.SIDEBAR_WIDTH

   frame.setDefaultCloseOperation(WindowConstants.DO_NOTHING_ON_CLOSE)
   frame.addWindowListener(new WindowAdapter:
      override def windowClosing(e: WindowEvent): Unit = onClose()
   )
   frame.setSize(style.windowSize.width, style.windowSize.height)
   frame.setLocationRelativeTo(null)
   frame.setIconImage(style.favicon.getImage)
   frame.setLayout(new BorderLayout())

   discard(menuBar.add(menus.file))
   discard(menuBar.add(menus.edit))
   menuBar.addMenu("View", Array.empty[MenuItem])
   discard(menuBar.add(menus.plugins))
   menuBar.addMenu("Help", Array.empty[MenuItem])
   discard(menuBar.add(Box.createGlue()))
   discard(menuBar.add(new MenuButton(LucideIcon.Hammer, "Build application", () => ())))
   discard(menuBar.add(new MenuButton(LucideIcon.Play, "Run application", MenuButton.PLAY_BUTTON, () => ())))
   discard(menuBar.add(new MenuButton(LucideIcon.SunMoon, "Change theme", () => ())))
   discard(menuBar.add(new MenuButton(LucideIcon.EllipsisVertical, "More...", new Insets(8, 2, 8, 2), () => ())))

   verticalSplit.setResizeWeight(0.2)
   verticalSplit.setContinuousLayout(false)
   horizontalSplit.setResizeWeight(0.75)
   horizontalSplit.setContinuousLayout(false)
   horizontalSplit.setDividerLocation(0)

   frame.add(horizontalSplit, BorderLayout.CENTER)
   frame.add(toolStrip.peer, BorderLayout.WEST)

   private val borderColor: Color = style.shiftAccent(-0.25f)
   menuBar.setBorder(BorderFactory.createMatteBorder(0, 0, 1, 0, borderColor))
   verticalSplit.setBorder(BorderFactory.createMatteBorder(0, 1, 0, 0, borderColor))

   def show(): Unit =
      frame.setVisible(true)

      SwingUtilities.invokeLater: () =>
         discard(frame.getRootPane.requestFocusInWindow())
         verticalSplit.setDividerLocation(verticalSplit.getHeight - XideStyle.BOTTOM_BAR_HEIGHT)

   def showSideBar(content: Option[Component]): Unit = content match
      case Some(component) =>
         sideBar.layout(component) = BorderPanel.Position.Center
         sideBar.revalidate()
         sideBar.repaint()

         if horizontalSplit.getDividerLocation <= 1 then
            horizontalSplit.setDividerLocation(sideBarWidth)

      case None =>
         if horizontalSplit.getDividerLocation > 1 then
            sideBarWidth = horizontalSplit.getDividerLocation

         horizontalSplit.setDividerLocation(0)

object XideWindow:

   final case class Menus(file: JMenu, edit: JMenu, plugins: JMenu)

   def setupLookAndFeel(): Unit =
      JFrame.setDefaultLookAndFeelDecorated(true)
      JDialog.setDefaultLookAndFeelDecorated(true)
      discard(FlatMTGitHubDarkIJTheme.setup())

      val style = XideStyle.getCurrent()
      val defaults = List[(String, AnyRef)](
         "TitlePane.iconSize"           -> new Dimension(XideStyle.ICON_WIDTH, XideStyle.ICON_HEIGHT),
         "TitlePane.titleMargins"       -> new Insets(12, 12, 12, 12),
         "TitlePane.font"               -> style.uiFont,
         "TabbedPane.tabHeight"         -> Integer.valueOf(36),
         "TabbedPane.tabInsets"         -> new Insets(6, 14, 6, 14),
         "TabbedPane.showTabSeparators" -> java.lang.Boolean.TRUE,
         "Component.focusWidth"         -> Integer.valueOf(3),
         "Component.focusColor"         -> new Color(172, 108, 64, 172),
         "FileChooser.font"             -> style.uiFont,
         "FileChooser.listFont"         -> style.uiFont,
         "FileChooser.textFont"         -> style.uiFont,
         "FileChooser.buttonFont"       -> style.uiFont,
         "FileChooser.labelFont"        -> style.uiFont,
         "PopupMenu.borderInsets"       -> new Insets(6, 0, 6, 0),
      )

      defaults.foreach((key, value) => discard(UIManager.put(key, value)))
