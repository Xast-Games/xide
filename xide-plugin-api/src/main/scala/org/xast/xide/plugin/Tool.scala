package org.xast.xide.plugin

import scala.swing.Component

import org.xast.xide.core.app.ToolId
import org.xast.xide.core.utils.LucideIcon

final case class SideBarTool(
   id: ToolId,
   title: String,
   icon: LucideIcon,
   kind: ToolKind,
   placement: ToolPlacement = ToolPlacement.Top,
   order: Int = 0,
   openAtStart: Boolean = false,
)

enum ToolKind:
   case Panel(create: XideHost => Component)
   case Action(run: XideHost => Unit)

enum ToolPlacement:
   case Top
   case Bottom

final case class BottomTab(
   title: String,
   create: XideHost => Component,
   label: Option[TabLabel] = None,
)

trait TabLabel:
   def text(host: XideHost): String
   def onChange(host: XideHost, listener: () => Unit): Subscription
