package org.xast.xide.ui.check

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.{ConcurrentHashMap, FutureTask}
import javax.swing.SwingUtilities

import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

import org.xast.xide.core.Workspace
import org.xast.xide.core.app.{AppEvent, CheckTrigger}
import org.xast.xide.core.config.{Setting, SettingKind, SettingsGroup, XideConfig}
import org.xast.xide.core.diagnostic.{Diagnostic, ProblemOrigin, Problems, Severity}
import org.xast.xide.core.log.Log
import org.xast.xide.core.utils.discard
import org.xast.xide.plugin.{Checker, LanguageSupport}

final class Checks(languages: List[LanguageSupport], config: () => XideConfig, isLibrary: Path => Boolean = _ => false):

   private val running = ConcurrentHashMap[ProblemOrigin, Process]()
   private val started = mutable.Set.empty[ProblemOrigin]

   Runtime.getRuntime.addShutdownHook(Thread(() => running.values.asScala.foreach(Checks.kill)))

   def run(file: Path, trigger: CheckTrigger, dispatch: AppEvent => Unit): Unit =
      for
         language <- languages
         checker  <- language.checker.toList
         settings <- CheckSettings.of(config(), language, checker).toList
         if !isLibrary(file)
         if language.claims(file) || settings.markers.exists(file.getFileName.toString == _)
         marked   <- Checks.marked(file, settings.markers).toList
      do
         val origin = ProblemOrigin(checker.name, Workspace.normalize(checker.root(marked)))

         if trigger == CheckTrigger.Saved || !started.contains(origin) then
            started += origin
            start(origin, checker, settings.command, dispatch)

   private def start(origin: ProblemOrigin, checker: Checker, command: List[String], dispatch: AppEvent => Unit): Unit =
      Option(running.remove(origin)).foreach(Checks.kill)

      val began = System.nanoTime()

      try
         val process = ProcessBuilder(command.asJava).directory(origin.root.toFile).start()
         process.getOutputStream.close()
         discard(running.put(origin, process))

         discard(Thread.ofVirtual().name(s"xide-check-${checker.name}").start: () =>
            val result = Checks.collect(process, checker, origin.root)

            SwingUtilities.invokeLater: () =>
               if running.remove(origin, process) then
                  Checks.report(origin, result, began)
                  dispatch(AppEvent.CheckFinished(origin, result))
         )
      catch
         case NonFatal(e) =>
            dispatch(AppEvent.CheckFinished(origin, Left(s"cannot run `${command.mkString(" ")}`: ${e.getMessage}")))

object Checks:

   private val errorLines = 20

   def marked(file: Path, markers: List[String]): Option[Path] =
      Iterator.iterate(Workspace.normalize(file).getParent)(_.getParent)
         .takeWhile(_ != null)
         .find(dir => markers.exists(marker => Files.exists(dir.resolve(marker))))

   private def collect(process: Process, checker: Checker, root: Path): Either[String, Map[Path, Vector[Diagnostic]]] =
      try
         val errors = FutureTask(() => String(process.getErrorStream.readAllBytes(), StandardCharsets.UTF_8))
         discard(Thread.ofVirtual().start(errors))

         val output = String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
         val code = process.waitFor()
         val found = checker.parse(output, root).map((file, problems) => Workspace.normalize(file) -> problems)

         if code != 0 && found.isEmpty then Left(tail(errors.get(), code)) else Right(found)
      catch
         case NonFatal(e) => Left(e.toString)

   private def tail(errors: String, code: Int): String =
      errors.linesIterator.map(_.trim).filter(_.nonEmpty).toVector.takeRight(errorLines) match
         case Vector() => s"exit code $code"
         case lines    => lines.mkString("\n")

   private def report(origin: ProblemOrigin, result: Either[String, Map[Path, Vector[Diagnostic]]], began: Long): Unit =
      result.foreach: files =>
         val problems = Problems.empty.updated(origin, files)
         val seconds = (System.nanoTime() - began) / 1e9

         Log.info(f"${origin.source}: ${problems.count(Severity.Error)} errors, ${problems.count(Severity.Warning)} warnings in ${origin.root} ($seconds%.1f s)")

   private def kill(process: Process): Unit =
      process.descendants().forEach(child => discard(child.destroy()))
      process.destroy()

final case class CheckSettings(command: List[String], markers: List[String])

object CheckSettings:

   final val section: String = "check"

   def enabled(language: LanguageSupport, checker: Checker): Setting[Boolean] =
      Setting(section, s"${language.id.value}.enabled", s"${language.name}: run ${checker.name}", s"Run ${checker.name} when a ${language.name} file is opened or saved and show its problems", true, SettingKind.Flag)

   def command(language: LanguageSupport, checker: Checker): Setting[List[String]] =
      Setting(section, s"${language.id.value}.command", s"${language.name}: ${checker.name} command", "The program and its arguments, one per line", checker.command, SettingKind.Texts)

   def markers(language: LanguageSupport, checker: Checker): Setting[List[String]] =
      Setting(section, s"${language.id.value}.markers", s"${language.name}: project markers", "Files that mark the folder the check runs in, one per line", checker.markers, SettingKind.Texts)

   def group(languages: List[LanguageSupport]): SettingsGroup =
      SettingsGroup("Checks", languages.flatMap: language =>
         language.checker.toList.flatMap(checker => List(enabled(language, checker), command(language, checker), markers(language, checker)))
      )

   def of(config: XideConfig, language: LanguageSupport, checker: Checker): Option[CheckSettings] =
      Option.when(enabled(language, checker).read(config)):
         CheckSettings(
            command = Some(command(language, checker).read(config)).filter(_.nonEmpty).getOrElse(checker.command),
            markers = markers(language, checker).read(config),
         )
