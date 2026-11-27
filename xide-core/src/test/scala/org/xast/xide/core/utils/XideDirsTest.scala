package org.xast.xide.core.utils

import java.nio.file.Path

class XideDirsTest extends munit.FunSuite:

   private def dir(os: String, env: (String, String)*): Path =
      XideDirs.configFor(os, "/home/me", env.toMap.get)

   test("linux"):
      assertEquals(dir("Linux"), Path.of("/home/me/.config/Xide"))
      assertEquals(dir("Linux", "XDG_CONFIG_HOME" -> "/cfg"), Path.of("/cfg/Xide"))
      assertEquals(dir("Linux", "XDG_CONFIG_HOME" -> " "), Path.of("/home/me/.config/Xide"))

   test("mac and windows"):
      assertEquals(dir("Mac OS X"), Path.of("/home/me/Library/Application Support/Xide"))
      assertEquals(dir("Windows 11", "APPDATA" -> "/appdata"), Path.of("/appdata/Xide"))
      assertEquals(dir("Windows 11"), Path.of("/home/me/Xide"))
