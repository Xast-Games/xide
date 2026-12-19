package org.xast.xide.ui.app

import javax.swing.JPanel

class FrameCounterTest extends munit.FunSuite:

   test("only a paint cycle with something dirty is a frame"):
      val counter = FrameCounter()

      counter.paintDirtyRegions()
      assertEquals(counter.take().count, 0)

      counter.addDirtyRegion(JPanel(), 0, 0, 10, 10)
      counter.paintDirtyRegions()
      counter.paintDirtyRegions()
      assertEquals(counter.take().count, 1)
      assertEquals(counter.take(), Frames(0, 0L, 0L))
