package org.xast.xide.core.diagnostic

import java.nio.file.Path

final case class Problems(found: Map[ProblemOrigin, Map[Path, Vector[Diagnostic]]] = Map.empty):

   def updated(origin: ProblemOrigin, files: Map[Path, Vector[Diagnostic]]): Problems =
      Problems(if files.isEmpty then found - origin else found + (origin -> files))

   def sources: Set[String] =
      found.keySet.map(_.source)

   def of(source: String, file: Path): Vector[Diagnostic] =
      found.toVector
         .collect { case (origin, files) if origin.source == source => files.getOrElse(file, Vector.empty) }
         .flatten

   def of(file: Path): Vector[Diagnostic] =
      found.values.toVector.flatMap(_.getOrElse(file, Vector.empty))

   def count(severity: Severity): Int =
      found.values.flatMap(_.values).flatten.count(_.severity == severity)

   def marks: Map[Path, Severity] =
      val marked = for
         files            <- found.values.toVector
         (file, problems) <- files.toVector
         severity         <- Problems.worst(problems).toList
         path             <- Iterator.iterate(file)(_.getParent).takeWhile(_ != null)
      yield path -> severity

      marked.foldLeft(Map.empty[Path, Severity]):
         case (marks, (path, severity)) =>
            marks.updated(path, marks.get(path).fold(severity)(Problems.worse(_, severity)))

object Problems:

   val empty: Problems = Problems()

   def worst(problems: Vector[Diagnostic]): Option[Severity] =
      problems.map(_.severity).filter(_ != Severity.Info).reduceOption(worse)

   private def worse(a: Severity, b: Severity): Severity =
      if a.ordinal <= b.ordinal then a else b

final case class ProblemOrigin(source: String, root: Path)
