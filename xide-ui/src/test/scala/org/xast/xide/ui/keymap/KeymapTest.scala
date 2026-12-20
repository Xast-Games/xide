package org.xast.xide.ui.keymap

import javax.swing.KeyStroke

import scala.swing.TextField

import org.xast.xide.core.config.XideConfig
import org.xast.xide.plugin.{Command, CommandId, Keys, MenuEntry, Scope, Subscription, XideHost}

class KeymapTest extends munit.FunSuite:

   private def key(text: String): KeyStroke = Keys.parse(text).get

   private def command(
      id: String,
      keys: String,
      scope: Scope = Scope.Global,
      enabled: Boolean = true,
   ): Command =
      Command(CommandId(id), id, Keys.parse(keys), scope, _ => enabled, _ => ())

   private def keymap(commands: Command*): (Keymap, List[String]) =
      Keymap.empty.add(commands.toList, Map.empty)

   private val host: XideHost = new XideHost:
      override def window = ???
      override def config = ???
      override def onConfigChanged(listener: org.xast.xide.core.config.XideConfig => Unit): Subscription = ???
      override def configFile = ???
      override def settings = Nil
      override def change[A](setting: org.xast.xide.core.config.Setting[A], value: Option[A]): Unit = ()
      override def workspace = ???
      override def onWorkspaceChanged(listener: org.xast.xide.core.Workspace => Unit): Subscription = ???
      override def activeEditor = None
      override def openEditors = Nil
      override def onActiveEditorChanged(listener: Option[org.xast.xide.plugin.ActiveEditor] => Unit): Subscription = ???
      override def problems = ???
      override def onProblemsChanged(listener: org.xast.xide.core.diagnostic.Problems => Unit): Subscription = ???
      override def openFile(file: java.nio.file.Path, at: Option[org.xast.xide.core.diagnostic.TextPosition]): Unit = ()
      override def showTool(id: org.xast.xide.core.app.ToolId): Unit = ()

   private val nowhere = Focus(textField = false, inEditor = false)
   private val inEditor = nowhere.copy(inEditor = true)

   private def resolved(map: Keymap, stroke: String, focus: Focus): Option[String] =
      map.resolve(key(stroke), focus, host).map(_.id.value)

   test("a command decides whether it is enabled from the host"):
      val sceneOnly = Command(CommandId("scene.duplicate"), "Duplicate", Keys.parse("control D"), Scope.Editor, _.activeEditor.isDefined, _ => ())
      val (map, _) = keymap(sceneOnly)

      assertEquals(resolved(map, "control D", inEditor), None)

   test("a parsed key equals the key of an event"):
      assertEquals(key("control shift O"), KeyStroke.getKeyStroke('O'.toInt, java.awt.event.InputEvent.CTRL_DOWN_MASK | java.awt.event.InputEvent.SHIFT_DOWN_MASK))

   test("typed keys equal the parsed ones"):
      import java.awt.event.KeyEvent.*
      assertEquals(Keys.ctrl(VK_S), key("control S"))
      assertEquals(Keys.ctrlShift(VK_O), key("control shift O"))
      assertEquals(Keys.ctrlAlt(VK_H), key("control alt H"))
      assertEquals(Keys.alt(VK_F4), key("alt F4"))
      assertEquals(Keys.plain(VK_DELETE), key("DELETE"))

   test("bare keys"):
      assert(Keys.isBare(key("F")))
      assert(Keys.isBare(key("shift 1")))
      assert(Keys.isBare(key("SPACE")))
      assert(!Keys.isBare(key("control F")))
      assert(!Keys.isBare(key("DELETE")))
      assert(!Keys.isBare(key("F5")))
      assert(!Keys.isBare(key("ESCAPE")))

   test("global commands work everywhere, editor commands only in the editor"):
      val (map, _) = keymap(
         command("global", "control K"),
         command("editor", "control L", Scope.Editor),
      )
      assertEquals(resolved(map, "control K", nowhere), Some("global"))
      assertEquals(resolved(map, "control K", inEditor), Some("global"))
      assertEquals(resolved(map, "control L", nowhere), None)
      assertEquals(resolved(map, "control L", inEditor), Some("editor"))

   test("editor commands only work when the focus is in the editor"):
      val (map, _) = keymap(command("xide.undo", "control Z", Scope.Editor))
      assertEquals(resolved(map, "control Z", nowhere), None)
      assertEquals(resolved(map, "control Z", inEditor), Some("xide.undo"))

   test("a text field keeps its own keys"):
      val (map, _) = keymap(command("xide.save", "control S"))
      assertEquals(resolved(map, "control S", nowhere.copy(textField = true)), None)

   test("text fields want typing and their bindings, not the rest"):
      val field = TextField()
      assert(TextFields.wants(field.peer, key("A")))
      assert(TextFields.wants(field.peer, key("DELETE")))
      assert(TextFields.wants(field.peer, key("control C")))
      assert(!TextFields.wants(field.peer, key("control S")))

      field.editable = false
      assert(!TextFields.wants(field.peer, key("A")))
      assert(TextFields.wants(field.peer, key("control C")))

   test("a disabled command leaves the key to the component"):
      val (map, _) = keymap(command("xide.saveAll", "control shift S", enabled = false))
      assertEquals(resolved(map, "control shift S", nowhere), None)

   test("the first command keeps a key, the next one loses it"):
      val (map, problems) = keymap(
         command("xide.save", "control S"),
         command("kebab.save", "control S", Scope.Editor),
      )
      assertEquals(resolved(map, "control S", inEditor), Some("xide.save"))
      assertEquals(map.commands.map(_.keys.isDefined), List(true, false))
      assertEquals(problems, List("Command `kebab.save`: Ctrl+S is already used by `xide.save`"))

   test("bare keys are dropped, they belong to the focused component"):
      val (map, problems) = keymap(command("kebab.focus", "F", Scope.Editor), command("kebab.delete", "DELETE"))
      assertEquals(map.commands.map(_.keys.isDefined), List(false, true))
      assertEquals(problems, List("Command `kebab.focus`: F needs Ctrl, Alt or Meta, keys like it belong to the focused component"))

   test("a command defined twice is skipped"):
      val (map, problems) = keymap(command("a", "control K"), command("a", "control L"))
      assertEquals(map.commands.size, 1)
      assertEquals(problems.size, 1)

   test("overrides replace or remove keys before conflicts are checked"):
      val overrides = Map(
         CommandId("xide.save") -> Some(key("control alt S")),
         CommandId("xide.exit") -> None,
      )
      val (map, problems) = Keymap.empty.add(
         List(command("xide.save", "control S"), command("kebab.save", "control S"), command("xide.exit", "control Q")),
         overrides,
      )
      assertEquals(problems, Nil)
      assertEquals(resolved(map, "control alt S", nowhere), Some("xide.save"))
      assertEquals(resolved(map, "control S", nowhere), Some("kebab.save"))
      assertEquals(resolved(map, "control Q", nowhere), None)

   test("menus give their commands, submenus included"):
      val (a, b, c) = (command("a", "control 1"), command("b", "control 2"), command("c", "control 3"))
      val entries = List(
         MenuEntry.Item(a),
         MenuEntry.Separator,
         MenuEntry.Submenu("More", List(MenuEntry.Item(b), MenuEntry.Submenu("Even more", List(MenuEntry.Item(c))))),
      )
      assertEquals(entries.flatMap(_.commands).map(_.id.value), List("a", "b", "c"))

   test("a menu shows the keys the keymap gave, not the wished ones"):
      val save = command("xide.save", "control S")
      val other = command("kebab.save", "control S")
      val (map, _) = Keymap.empty.add(List(save, other), Map(CommandId("xide.save") -> Some(key("control alt S"))))
      assertEquals(map.bound(save).keys, Some(key("control alt S")))
      assertEquals(map.bound(other).keys, Some(key("control S")))
      assertEquals(map.bound(command("unknown", "control U")).keys, Some(key("control U")))

   test("overrides are read from the keymap section"):
      val config = XideConfig.parse(
         """[config.keymap."xide.save"]
           |description = "Save"
           |value = "control alt S"
           |
           |[config.keymap."xide.exit"]
           |description = "Exit"
           |value = ""
           |
           |[config.keymap."xide.bad"]
           |description = "Broken"
           |value = "not a key at all"
           |""".stripMargin
      ).toOption.get._1
      val overrides = KeymapConfig.overrides(config)
      assertEquals(
         overrides,
         Map(CommandId("xide.save") -> Some(key("control alt S")), CommandId("xide.exit") -> None),
      )
