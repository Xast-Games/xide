package org.xast.xide.ui.app

import java.awt.Window
import java.awt.event.{ComponentAdapter, ComponentEvent}
import java.awt.event.KeyEvent.VK_F3
import javax.swing.{BorderFactory, JComponent, JLabel, JLayeredPane, RepaintManager, Timer, UIManager}

import org.xast.xide.plugin.{Command, CommandId, Keys}
import org.xast.xide.ui.utils.XideStyle

final class FrameTimeOverlay(window: () => Option[XideWindow]):

   private val counter = FrameCounter()
   private val label = new JLabel()
   private val timer = new Timer(FrameTimeOverlay.intervalMs, _ => update())

   label.setOpaque(true)
   label.setVisible(false)
   label.setFont(XideStyle.getCurrent().codeFont.deriveFont(13f))
   label.setForeground(UIManager.getColor("Label.foreground"))
   label.setBackground(XideStyle.getCurrent().shiftAccent(0.4f))
   label.setBorder(BorderFactory.createEmptyBorder(4, 10, 4, 10))

   val command: Command = Command(
      id    = CommandId("xide.frameTime"),
      title = "Frame time",
      keys  = Some(Keys.plain(VK_F3)),
      run   = _ => toggle(),
   )

   def toggle(): Unit =
      if label.isVisible then
         timer.stop()
         label.setVisible(false)
      else
         window().foreach(show)

   private def show(window: XideWindow): Unit =
      val layers = window.peer.getLayeredPane

      if label.getParent == null then
         layers.add(label, JLayeredPane.PALETTE_LAYER)
         layers.addComponentListener(new ComponentAdapter:
            override def componentResized(e: ComponentEvent): Unit = place()
         )

      if RepaintManager.currentManager(layers) ne counter then
         RepaintManager.setCurrentManager(counter)

      val _ = counter.take()
      label.setText("frame …")
      label.setVisible(true)
      place()
      timer.start()

   private def update(): Unit =
      val frames = counter.take()

      if frames.count > 0 then
         val average = frames.total / frames.count
         val text = f"frame ${average / 1e6}%.1f ms · max ${frames.slowest / 1e6}%.1f ms · ≈${1e9 / Math.max(1L, average)}%.0f fps"

         if text != label.getText then
            label.setText(text)
            place()

   private def place(): Unit =
      window().foreach: window =>
         val root = window.peer.getRootPane
         val top = root.getContentPane.getY
         val size = label.getPreferredSize

         label.setBounds(root.getLayeredPane.getWidth - size.width - FrameTimeOverlay.margin, top + FrameTimeOverlay.margin, size.width, size.height)

object FrameTimeOverlay:

   private val intervalMs: Int = 1000
   private val margin: Int = 8

final class FrameCounter extends RepaintManager:

   @volatile private var dirty = false
   private var count = 0
   private var total = 0L
   private var slowest = 0L

   override def addDirtyRegion(component: JComponent, x: Int, y: Int, w: Int, h: Int): Unit =
      dirty = true
      super.addDirtyRegion(component, x, y, w, h)

   override def addDirtyRegion(window: Window, x: Int, y: Int, w: Int, h: Int): Unit =
      dirty = true
      super.addDirtyRegion(window, x, y, w, h)

   override def paintDirtyRegions(): Unit =
      val painting = dirty
      dirty = false
      val start = System.nanoTime()

      super.paintDirtyRegions()

      if painting then
         val time = System.nanoTime() - start
         count += 1
         total += time
         slowest = Math.max(slowest, time)

   def take(): Frames =
      val frames = Frames(count, total, slowest)
      count = 0
      total = 0L
      slowest = 0L
      frames

final case class Frames(count: Int, total: Long, slowest: Long)
