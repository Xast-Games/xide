package org.xast.xide.core.config

import java.nio.file.{Files, Path}

import org.xast.xide.core.event.EventBus

class XideConfigTest extends munit.FunSuite:

   private val dir = FunFixture[Path](
      setup    = _ => Files.createTempDirectory("xide"),
      teardown = _ => (),
   )

   private def load(path: Path): XideConfig = XideConfig.load(new EventBus(), path)

   dir.test("a missing config is created and can be read again"): dir =>
      val path = dir.resolve("missing").resolve("xide.toml")

      assert(load(path).getFields.isEmpty)
      assert(Files.exists(path))
      assert(load(path).getFields.isEmpty)

   dir.test("an empty file is an empty config"): dir =>
      assert(load(Files.createFile(dir.resolve("xide.toml"))).getFields.isEmpty)

   dir.test("a broken file is kept"): dir =>
      for text <- List("[config\nbroken = ", "config = 5\n") do
         val path = Files.writeString(dir.resolve("xide.toml"), text)
         assert(load(path).getFields.isEmpty)
         assertEquals(Files.readString(path), text)

   dir.test("values are read"): dir =>
      val path = Files.writeString(
         dir.resolve("xide.toml"),
         """[config.editor.theme]
           |description = "Theme"
           |value = "dark"
           |
           |[config.editor.wrap]
           |description = "Wrap lines"
           |value = true
           |""".stripMargin,
      )
      val config = load(path)
      assertEquals(config.getString("editor", "theme", ""), "dark")
      assertEquals(config.getBoolean("editor", "wrap", false), true)
