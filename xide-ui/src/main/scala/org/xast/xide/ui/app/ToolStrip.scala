package org.xast.xide.ui.app

import java.awt.{Color, Insets}
import javax.swing.BorderFactory

import scala.swing.{BorderPanel, BoxPanel, Button, Orientation}

import org.xast.xide.plugin.{SideBarTool, ToolPlacement}
import org.xast.xide.ui.utils.XideStyle

final class ToolStrip(
   tools: List[SideBarTool], 
   onClick: SideBarTool => Unit,
) extends BorderPanel:

   private val style = XideStyle.getCurrent()
   private val top = new BoxPanel(Orientation.Vertical)
   private val bottom = new BoxPanel(Orientation.Vertical)

   tools.sortBy(_.order).foreach: tool =>
      val box = if tool.placement == ToolPlacement.Top then top else bottom
      box.contents += button(tool)

   private val inner = new BorderPanel:
      layout(top) = BorderPanel.Position.North
      layout(bottom) = BorderPanel.Position.South
      border = BorderFactory.createEmptyBorder(2, 2, 2, 2)

   layout(inner) = BorderPanel.Position.West
   border = BorderFactory.createMatteBorder(0, 0, 0, 1, style.shiftAccent(-0.25f))

   private def button(tool: SideBarTool): Button =
      val button = Button("")(onClick(tool))
      button.icon = tool.icon.icon(24, if style.isDarkTheme then Color.WHITE else Color.BLACK)
      button.tooltip = tool.title
      button.margin = new Insets(8, 8, 8, 8)
      button
