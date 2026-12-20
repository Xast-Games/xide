package org.xast.xide.kebab_plugin

import scala.jdk.CollectionConverters.*

import org.xast.kebab.logging.{LogEntry, LogLevel, LogService}
import org.xast.xide.core.log.{Log, LogLevel as XideLevel}

object KebabLogs:

   private var forwarded: Option[LogEntry] = None

   def start(): Unit =
      LogService.get().addListener(() => forward())
      forward()

   private def forward(): Unit =
      fresh().foreach: entry =>
         Log.log(level(entry.level), s"Kebab: ${entry.message}", Option(entry.cause))

   private def fresh(): List[LogEntry] = synchronized:
      val entries = LogService.get().entries().asScala.toList
      val seen = forwarded.map(last => entries.lastIndexWhere(_ eq last)).getOrElse(-1)
      val unseen = entries.drop(seen + 1)

      unseen.lastOption.foreach(last => forwarded = Some(last))
      unseen

   private def level(level: LogLevel): XideLevel = level match
      case LogLevel.INFO  => XideLevel.Info
      case LogLevel.WARN  => XideLevel.Warn
      case LogLevel.ERROR => XideLevel.Error
