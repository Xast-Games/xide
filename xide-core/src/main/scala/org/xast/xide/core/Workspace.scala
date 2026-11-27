package org.xast.xide.core

import java.nio.file.{Files, Path}

enum Workspace:
   case Blank
   case Directory(dir: Path)
   case ExistingFile(file: Path)
   case NewFile(file: Path)
   case Combined(parts: Vector[Workspace])

   def hasMultipleDirs: Boolean = this match
      case Combined(parts) => parts.count(_.isInstanceOf[Directory]) > 1
      case _               => false

   def directory: Option[Path] = this match
      case Directory(dir)  => Some(dir)
      case Combined(parts) => parts.flatMap(_.directory).headOption
      case _               => None

   def path: Option[Path] = this match
      case Directory(dir)      => Some(dir)
      case ExistingFile(file)  => Some(file)
      case NewFile(file)       => Some(file)
      case Blank | Combined(_) => None

   def files: Vector[Path] = this match
      case ExistingFile(file)   => Vector(file)
      case NewFile(file)        => Vector(file)
      case Combined(parts)      => parts.flatMap(_.files)
      case Blank | Directory(_) => Vector.empty

   def withFile(file: Path, exists: Boolean): Workspace =
      val added = if exists then ExistingFile(file) else NewFile(file)

      this match
         case Blank           => added
         case Combined(parts) => Workspace.combine(Workspace.putFile(parts, file, added))
         case single          => Workspace.combine(Workspace.putFile(Vector(single), file, added))

   def fileSaved(file: Path): Workspace = this match
      case NewFile(`file`) => ExistingFile(file)
      case Combined(parts) => Workspace.combine(parts.map(_.fileSaved(file)))
      case other           => other

object Workspace:

   enum PathKind:
      case Directory
      case File
      case Missing

   def normalize(path: Path): Path = path.toAbsolutePath.normalize

   def kindOf(path: Path): PathKind =
      if Files.isDirectory(path) then PathKind.Directory
      else if Files.exists(path) then PathKind.File
      else PathKind.Missing

   def of(path: Path, kind: PathKind): Workspace = kind match
      case PathKind.Directory => Directory(path)
      case PathKind.File      => ExistingFile(path)
      case PathKind.Missing   => NewFile(path)

   def combine(parts: Vector[Workspace]): Workspace = parts.distinct match
      case Vector()       => Blank
      case Vector(single) => single
      case several        => Combined(several)

   def fromArgs(
      args: Seq[String], 
      kindOf: Path => PathKind = kindOf,
   ): Workspace =
      combine(
         args.toVector
            .map(arg => normalize(Path.of(arg)))
            .map(path => of(path, kindOf(path)))
      )

   private def putFile(
      parts: Vector[Workspace], 
      file: Path, 
      added: Workspace,
   ): Vector[Workspace] =
      if parts.exists(_.files.contains(file)) then
         parts.map(part => if part.files.contains(file) then added else part)
      else
         parts :+ added
