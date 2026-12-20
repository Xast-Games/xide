package org.xast.xide.ui.check

import java.nio.file.{Files, Path}
import java.util.concurrent.{CountDownLatch, TimeUnit}

import org.xast.xide.core.app.{AppEvent, CheckTrigger}
import org.xast.xide.core.config.{ConfigField, ConfigValue, XideConfig}
import org.xast.xide.core.diagnostic.{Diagnostic, ProblemOrigin, Severity, TextPosition, TextRange}
import org.xast.xide.plugin.{Checker, Grammar, LanguageId, LanguageSupport}

class ChecksTest extends munit.FunSuite:

   private val project = FunFixture[Path](
      setup = _ =>
         val root = Files.createTempDirectory("xide-check")
         Files.createDirectories(root.resolve("src/inner"))
         Files.writeString(root.resolve("project.mark"), "")
         Files.writeString(root.resolve("src/inner/a.txt"), "")
         root.toRealPath(),
      teardown = root =>
         Files.walk(root).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete),
   )

   private object Echo extends Checker:
      override def name: String = "echo"
      override def markers: List[String] = List("project.mark")
      override def command: List[String] = List("sh", "-c", "pwd; echo oops >&2; exit 3")
      override def parse(output: String, root: Path): Map[Path, Vector[Diagnostic]] =
         output.linesIterator.map(line => Path.of(line, "src/inner/a.txt") -> Vector(problem)).toMap

   private object Text extends LanguageSupport:
      override def id: LanguageId = LanguageId("text")
      override def name: String = "Text"
      override def claims(file: Path): Boolean = file.toString.endsWith(".txt")
      override def grammar: Grammar = Grammar("", "", "")
      override def checker: Option[Checker] = Some(Echo)

   private val problem = Diagnostic(TextRange(TextPosition(0, 0), TextPosition(0, 1)), Severity.Error, "oops")

   private def config(fields: (String, ConfigValue)*): XideConfig =
      XideConfig(Map(CheckSettings.section -> fields.map((name, value) => name -> ConfigField("", value)).toMap))

   private def checked(checks: Checks, file: Path, trigger: CheckTrigger = CheckTrigger.Saved): List[AppEvent] =
      val done = CountDownLatch(1)
      var events = List.empty[AppEvent]
      checks.run(file, trigger, event => { events :+= event; done.countDown() })
      done.await(10, TimeUnit.SECONDS)
      events

   project.test("the nearest folder with a marker is the root"): root =>
      assertEquals(Checks.marked(root.resolve("src/inner/a.txt"), List("project.mark")), Some(root))
      assertEquals(Checks.marked(root.resolve("src/inner/a.txt"), List("nothing.here")), None)

   project.test("the check runs in the root and its output becomes problems"): root =>
      val file = root.resolve("src/inner/a.txt")

      assertEquals(
         checked(Checks(List(Text), () => XideConfig.empty), file),
         List(AppEvent.CheckFinished(ProblemOrigin("echo", root), Right(Map(file -> Vector(problem))))),
      )

   project.test("a failed check without output tells what it printed"): root =>
      val checks = Checks(List(Text), () => config("text.command" -> ConfigValue.Texts(List("sh", "-c", "echo broken manifest >&2; exit 101"))))

      assertEquals(
         checked(checks, root.resolve("src/inner/a.txt")),
         List(AppEvent.CheckFinished(ProblemOrigin("echo", root), Left("broken manifest"))),
      )

   project.test("saving a marker file checks its project, other files are left alone"): root =>
      val checks = Checks(List(Text), () => XideConfig.empty)

      assertEquals(checked(checks, root.resolve("project.mark")).size, 1)
      checks.run(root.resolve("notes.md"), CheckTrigger.Saved, _ => fail("checked"))

   project.test("the config turns the check off or changes its markers"): root =>
      val file = root.resolve("src/inner/a.txt")

      assertEquals(CheckSettings.of(config("text.enabled" -> ConfigValue.Bool(false)), Text, Echo), None)
      assertEquals(Checks(List(Text), () => config("text.markers" -> ConfigValue.Texts(List("Other.toml")))).run(file, CheckTrigger.Saved, _ => fail("checked")), ())

   project.test("opening a file checks its root only once, saving checks it again"): root =>
      val checks = Checks(List(Text), () => XideConfig.empty)
      val file = root.resolve("src/inner/a.txt")

      assertEquals(checked(checks, file, CheckTrigger.Opened).size, 1)
      checks.run(file, CheckTrigger.Opened, _ => fail("checked twice"))
      assertEquals(checked(checks, file, CheckTrigger.Saved).size, 1)
