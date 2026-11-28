package org.xast.xide.ui.utils

import java.io.File

import org.xast.xide.core.utils.LucideIcon

object FileIconProvider:

   def getIconForFile(file: File): LucideIcon =
      val name = file.getName.toLowerCase

      if file.isDirectory then 
         LucideIcon.Folder

      else if name.endsWith(".rs") then 
         LucideIcon.Component
         
      else if name.endsWith(".hs") then 
         LucideIcon.Variable

      else if name.endsWith(".toml") || name.endsWith(".ini") then 
         LucideIcon.Bolt

      else if name.endsWith(".xst") then 
         LucideIcon.ScrollText

      else if name.endsWith(".java") then 
         LucideIcon.Coffee
         
      else LucideIcon.File
