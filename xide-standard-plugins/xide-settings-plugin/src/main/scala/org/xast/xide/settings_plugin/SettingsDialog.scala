package org.xast.xide.settings_plugin

import java.awt.Dimension

import scala.swing.{Dialog, Label, Window}

class SettingsDialog(owner: Window) extends Dialog(owner):

   title    = "Settings"
   modal    = true
   contents = new Label("Settings go here")
   size     = Dimension(700, 500)

   setLocationRelativeTo(owner)
