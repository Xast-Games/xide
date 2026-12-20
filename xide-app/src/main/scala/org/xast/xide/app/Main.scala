package org.xast.xide.app

import scala.swing.Swing

import org.xast.xide.core.Workspace
import org.xast.xide.core.config.{XideConfig, XideConfigStore}
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.XideDirs
import org.xast.xide.plugin.PluginLoader
import org.xast.xide.ui.app.{XideApp, XideWindow}
import org.xast.xide.ui.utils.{XideStyle, XideTheme}

object Main:

   def main(args: Array[String]): Unit = Swing.onEDT:
      val store = XideConfigStore(XideDirs.config.resolve(XideConfig.fileName))
      val config = store.load()

      XideStyle.setCurrent(XideStyle.defaultStyle(XideTheme.of(config), XideStyle.fontSize.read(config).toFloat))
      XideWindow.setupLookAndFeel()

      val workspace = Workspace.fromArgs(args.toSeq)
      if workspace.hasMultipleDirs then
         Log.error("Workspace cannot contains multiple folders")
         System.exit(-1)

      XideApp(workspace, PluginLoader.load(), store, config).start()
