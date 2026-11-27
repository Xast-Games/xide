package org.xast.xide.settings_plugin

import java.awt.{BorderLayout, Dialog, Window}
import javax.swing.{JDialog, JLabel}

class SettingsDialog(owner: Window) extends JDialog(owner, "Settings", Dialog.ModalityType.APPLICATION_MODAL):

   setSize(700, 500)
   setLocationRelativeTo(owner)
   setLayout(new BorderLayout())

   add(new JLabel("Settings go here"), BorderLayout.CENTER)
