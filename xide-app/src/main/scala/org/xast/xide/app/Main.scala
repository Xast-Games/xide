package org.xast.xide.app

import javax.swing.SwingUtilities

import org.xast.xide.core.PluginManager
import org.xast.xide.core.Workspace
import org.xast.xide.core.config.XideConfig
import org.xast.xide.core.event.EventBus
import org.xast.xide.core.log.Log
import org.xast.xide.plugin.PluginLoader
import org.xast.xide.ui.MainFrame
import org.xast.xide.ui.app.XideApp
import org.xast.xide.ui.utils.XideStyle

object Main:
    def main(args: Array[String]): Unit = SwingUtilities.invokeLater(() =>
        XideStyle.setCurrent(XideStyle.defaultStyle)
        MainFrame.setupLookAndFeel()

        val pm = new PluginManager()
        pm.loadPlugins()

        val workspace = Workspace.fromArgs(args.toSeq)
        if workspace.hasMultipleDirs then
            Log.error("Workspace cannot contains multiple folders")
            System.exit(-1)

        val eventBus = new EventBus()
        val config = XideConfig.load(eventBus)
        val app = new XideApp(workspace, PluginLoader.load(), eventBus, config)
        val frame = new MainFrame(
            pm.getRegistry,
            eventBus,
            config,
            app
        )

        frame.loadPlugins()
        frame.setTitle("Xide")
        frame.show()
        app.start()
    )
