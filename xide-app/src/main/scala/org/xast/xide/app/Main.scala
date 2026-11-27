package org.xast.xide.app

import javax.swing.SwingUtilities

import org.xast.xide.core.Workspace
import org.xast.xide.core.config.{XideConfig, XideConfigStore}
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.XideDirs
import org.xast.xide.plugin.PluginLoader
import org.xast.xide.ui.app.{XideApp, XideWindow}
import org.xast.xide.ui.utils.XideStyle

object Main:

   def main(args: Array[String]): Unit = SwingUtilities.invokeLater: () =>
      XideStyle.setCurrent(XideStyle.defaultStyle)
      XideWindow.setupLookAndFeel()

      val workspace = Workspace.fromArgs(args.toSeq)
      if workspace.hasMultipleDirs then
         Log.error("Workspace cannot contains multiple folders")
         System.exit(-1)

      val config = XideConfigStore(XideDirs.config.resolve(XideConfig.fileName)).load()

      XideApp(workspace, PluginLoader.load(), config).start()
