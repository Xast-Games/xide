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

   test("cache"):
      def cache(os: String, env: (String, String)*): Path =
         XideDirs.cacheFor(os, "/home/me", env.toMap.get)

      assertEquals(cache("Linux"), Path.of("/home/me/.cache/Xide"))
      assertEquals(cache("Linux", "XDG_CACHE_HOME" -> "/c"), Path.of("/c/Xide"))
      assertEquals(cache("Mac OS X"), Path.of("/home/me/Library/Caches/Xide"))
      assertEquals(cache("Windows 11", "LOCALAPPDATA" -> "/local"), Path.of("/local/Xide"))
