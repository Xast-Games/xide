package org.xast.xide.core.utils

import java.awt.Color

import scala.collection.mutable

import com.formdev.flatlaf.extras.FlatSVGIcon
import com.formdev.flatlaf.extras.FlatSVGIcon.ColorFilter

enum LucideIcon(val fileName: String):
   case FolderTree extends LucideIcon("folder-tree")
   case FileSearchCorner extends LucideIcon("file-search-corner")
   case Cog extends LucideIcon("cog")
   case Bolt extends LucideIcon("bolt")
   case Component extends LucideIcon("component")
   case File extends LucideIcon("file")
   case FileX extends LucideIcon("file-x")
   case ListTree extends LucideIcon("list-tree")
   case SlidersHorizontal extends LucideIcon("sliders-horizontal")
   case Folder extends LucideIcon("folder")
   case Package extends LucideIcon("package")
   case Parentheses extends LucideIcon("parentheses")
   case ScrollText extends LucideIcon("scroll-text")
   case Variable extends LucideIcon("variable")
   case X extends LucideIcon("x")
   case Coffee extends LucideIcon("coffee")
   case CircleX extends LucideIcon("circle-x")
   case Info extends LucideIcon("info")
   case Hammer extends LucideIcon("hammer")
   case Play extends LucideIcon("play")
   case EllipsisVertical extends LucideIcon("ellipsis-vertical")
   case SunMoon extends LucideIcon("sun-moon")
   case Boxes extends LucideIcon("boxes")
   case Search extends LucideIcon("search")
   case TriangleAlert extends LucideIcon("triangle-alert")
   case PanelBottom extends LucideIcon("panel-bottom")
   case ChevronDown extends LucideIcon("chevron-down")
   case ChevronRight extends LucideIcon("chevron-right")
   case CaseSensitive extends LucideIcon("case-sensitive")
   case WholeWord extends LucideIcon("whole-word")
   case Regex extends LucideIcon("regex")
   case ReplaceAll extends LucideIcon("replace-all")
   case Replace extends LucideIcon("replace")
   case ListFilter extends LucideIcon("list-filter")
   case Plus extends LucideIcon("plus")
   case Focus extends LucideIcon("focus")
   case RotateCcw extends LucideIcon("rotate-ccw")
   case FileCog extends LucideIcon("file-cog")

   def icon(size: Int, tint: Color): FlatSVGIcon =
      val icon = LucideIcon.base(this).derive(size, size)
      icon.setColorFilter(ColorFilter(_ => tint))
      icon

object LucideIcon:

   private val cache: mutable.Map[LucideIcon, FlatSVGIcon] = mutable.Map.empty

   private def base(icon: LucideIcon): FlatSVGIcon =
      cache.getOrElseUpdate(icon, FlatSVGIcon(s"icons/lucide/${icon.fileName}.svg"))
