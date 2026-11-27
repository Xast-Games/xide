package org.xast.xide.plugin

class PluginLoaderTest extends munit.FunSuite:

   test("a broken plugin does not stop the others"):
      assertEquals(PluginLoader.load().map(_.id.value), List("good", "other"))
