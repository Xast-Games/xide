package org.xast.xide.logs_plugin

import org.xast.xide.core.log.LogLevel

import scala.swing.Table

class LogLevelRenderer extends Table.LabelRenderer[LogLevel](
   level => (
      level.toIcon, 
      level.toString
   )
):

   override def configure(
      table: Table,
      isSelected: Boolean,
      hasFocus: Boolean,
      level: LogLevel,
      row: Int,
      column: Int,
   ): Unit =
      super.configure(
         table, 
         isSelected, 
         hasFocus, 
         level, 
         row, 
         column,
      )

      if !isSelected then
         component.foreground = level.toColor
