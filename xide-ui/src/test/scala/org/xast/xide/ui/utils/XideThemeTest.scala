package org.xast.xide.ui.utils

import org.xast.xide.core.config.{ConfigField, ConfigValue, XideConfig}

class XideThemeTest extends munit.FunSuite:

   private def configured(name: String): XideConfig =
      XideConfig(Map(XideTheme.setting.section -> Map(XideTheme.setting.key -> ConfigField("", ConfigValue.Text(name)))))

   test("Sosumi is the default theme"):
      assertEquals(XideTheme.of(XideConfig.empty).name, "Sosumi")

   test("a theme is chosen by its name in any case"):
      assertEquals(XideTheme.of(configured("frutiger")).name, "Frutiger")
      assertEquals(XideTheme.of(configured(" Sosumi ")).name, "Sosumi")

   test("an unknown theme falls back to Sosumi"):
      assertEquals(XideTheme.of(configured("Solarized")).name, "Sosumi")
