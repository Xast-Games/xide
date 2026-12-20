package org.xast.xide.core.config

import java.nio.file.{Files, Path}

class XideConfigTest extends munit.FunSuite:

   private val dir = FunFixture[Path](
      setup    = _ => Files.createTempDirectory("xide"),
      teardown = _ => (),
   )

   private def load(path: Path): XideConfig = XideConfigStore(path).load()

   dir.test("a missing config is created and can be read again"): dir =>
      val path = dir.resolve("missing").resolve("xide.toml")

      assertEquals(load(path), XideConfig.empty)
      assert(Files.exists(path))
      assertEquals(load(path), XideConfig.empty)

   dir.test("an empty file is an empty config"): dir =>
      assertEquals(load(Files.createFile(dir.resolve("xide.toml"))), XideConfig.empty)

   dir.test("a broken file is kept"): dir =>
      for text <- List("[config\nbroken = ", "config = 5\n") do
         val path = Files.writeString(dir.resolve("xide.toml"), text)
         assertEquals(load(path), XideConfig.empty)
         assertEquals(Files.readString(path), text)

   test("values of every kind are read"):
      val text =
         """[config.editor.theme]
           |description = "Theme"
           |value = "dark"
           |
           |[config.editor.wrap]
           |value = true
           |
           |[config.editor.tab]
           |value = 4
           |
           |[config.editor.zoom]
           |value = 1.5
           |
           |[config.editor.rulers]
           |value = ["80", "120"]
           |""".stripMargin

      val (config, problems) = XideConfig.parse(text).toOption.get
      assertEquals(problems, Nil)
      assertEquals(config.string("editor", "theme"), Some("dark"))
      assertEquals(config.field("editor", "theme").map(_.description), Some("Theme"))
      assertEquals(config.boolean("editor", "wrap"), Some(true))
      assertEquals(config.int("editor", "tab"), Some(4L))
      assertEquals(config.float("editor", "zoom"), Some(1.5))
      assertEquals(config.strings("editor", "rulers"), Some(List("80", "120")))
      assertEquals(config.int("editor", "theme"), None)
      assertEquals(config.string("missing", "theme"), None)

   test("quoted keys lose their quotes, bad records are reported"):
      val text =
         """[config.keymap."xide.save"]
           |value = "control alt S"
           |
           |[config.keymap.broken]
           |description = "no value"
           |""".stripMargin

      val (config, problems) = XideConfig.parse(text).toOption.get
      assertEquals(config.string("keymap", "xide.save"), Some("control alt S"))
      assertEquals(problems, List("Config `keymap.broken`: no `value`"))

   test("a changed config is written back as it is read, other tables are kept"):
      val original =
         """title = "mine"
           |
           |[config.editor]
           |old = { value = 1 }
           |
           |[[main]]
           |param = 42
           |""".stripMargin

      val config = XideConfig.empty
         .updated("editor", "fontSize", Some(ConfigField("Size", ConfigValue.Integer(18))))
         .updated("check", "rust.command", Some(ConfigField("Say \"hi\"", ConfigValue.Texts(List("cargo", "check")))))

      val merged = XideConfig.merge(original, config)
      assert(merged.startsWith("title = \"mine\"\n\n[config.check]\n"), merged)
      assert(merged.contains("[[main]]\nparam = 42"), merged)
      assert(!merged.contains("old"), merged)
      assertEquals(XideConfig.parse(merged).map(_._1), Right(config))

   test("removing the last record removes its section"):
      val config = XideConfig.empty.updated("editor", "fontSize", Some(ConfigField("", ConfigValue.Integer(18))))
      assertEquals(config.updated("editor", "fontSize", None), XideConfig.empty)
      assertEquals(XideConfig.merge("[config]\n", XideConfig.empty), "\n")

   test("a setting falls back to its default for missing, mistyped and unknown values"):
      val theme = Setting("appearance", "theme", "Theme", "", "Sosumi", SettingKind.Choice(List("Sosumi", "Frutiger")))
      val size = Setting("editor", "fontSize", "Size", "", 22L, SettingKind.Number(8, 72))

      def holding(value: ConfigValue) = XideConfig.empty.updated("appearance", "theme", Some(ConfigField("", value))).updated("editor", "fontSize", Some(ConfigField("", value)))

      assertEquals(theme.read(XideConfig.empty), "Sosumi")
      assertEquals(theme.read(holding(ConfigValue.Text(" frutiger "))), "Frutiger")
      assertEquals(theme.read(holding(ConfigValue.Text("Neon"))), "Sosumi")
      assertEquals(size.read(holding(ConfigValue.Integer(500))), 72L)
      assertEquals(size.read(holding(ConfigValue.Text("big"))), 22L)
