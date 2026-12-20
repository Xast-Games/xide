package org.xast.xide.ui.navigation

import java.nio.file.Path

import scala.util.Using
import scala.util.control.NonFatal

import io.github.treesitter.jtreesitter.{Parser, Tree}

import org.xast.xide.core.diagnostic.TextPosition
import org.xast.xide.core.log.Log
import org.xast.xide.plugin.{Declaration, Declarations, Target, TextEdit}

final class Completer(tree: SymbolTree, index: Option[SymbolIndex], file: Path):

   def complete(text: String, at: TextPosition): Completions =
      val lineStart = Iterator.iterate(0)(i => text.indexOf('\n', i) + 1).drop(at.line).next()
      val offset = lineStart + at.column
      val prefix = text.substring(lineStart, offset).reverseIterator.takeWhile(Character.isJavaIdentifierPart).mkString.reverse
      val start = TextPosition(at.line, at.column - prefix.length)
      val empty = Completions(start, prefix, Vector.empty)
      val importing = (definedIn: Path, name: String, kind: String) =>
         try tree.symbols.importing(text, file, definedIn, name, kind)
         catch case NonFatal(e) =>
            Log.warn(s"Cannot add an import to `$file`: $e")
            None

      if prefix.headOption.exists(_.isDigit) then empty
      else
         val probe = if prefix.isEmpty then text.substring(0, offset) + Completer.placeholder + text.substring(offset) else text

         Using.resource(Parser(tree.language)): parser =>
            tree.parse(parser, probe)(parsed => Completions(start, prefix, items(parsed, probe, start, offset - prefix.length, prefix, at), importing))
         .getOrElse(empty)

   private def items(parsed: Tree, text: String, start: TextPosition, startOffset: Int, prefix: String, at: TextPosition): Vector[Completion] =
      val own = tree.definitions(parsed, text, file, library = false).filterNot(_.name == Completer.placeholder)
      val identifier = tree.identifierAt(parsed, text, start)

      val declaring = identifier.exists: identifier =>
         own.exists(_.range == identifier.range) || tree.localFor(parsed, text, identifier, file).exists(_.range == identifier.range)

      if declaring || tree.literalAt(parsed, TextPosition(at.line, Math.max(0, at.column - 1))) then Vector.empty
      else
         val module = tree.moduleOf(file).fold(Nil)(_.path)

         val target =
            try tree.symbols.completion(text, start, module, declarations(own))
            catch case NonFatal(e) =>
               Log.warn(s"Cannot tell what to complete in `$file`: $e")
               Target.Names(Nil)

         val candidates = target match
            case Target.Members(owners) if owners.nonEmpty =>
               owners.toVector.zipWithIndex.flatMap: (owner, depth) =>
                  val (libraries, project) = index.toVector.flatMap(_.members(owner, file)).partition(_.library)
                  val mine = own.filter(_.container.contains(owner)) ++ project
                  val members = if mine.nonEmpty then mine else libraries

                  members.map(definition => candidate(definition, depth + (if definition.file == file then 1 else if definition.library then 3 else 2), where = false))

            case Target.Members(_) =>
               if prefix.isEmpty then Vector.empty
               else named(own, prefix).filter(_.container.isDefined).map(definition => candidate(definition, tierOf(definition, Nil), where = true))

            case Target.Inside(path) =>
               (if path == module then own.filter(_.container.isEmpty) else Vector.empty).map(candidate(_, 1, where = false)) ++
               index.toVector.flatMap(_.inside(path, file, deep = prefix.nonEmpty)).map: (definition, direct) =>
                  candidate(definition, tierOf(definition, Nil) + (if direct then 0 else 2), where = !direct)

            case Target.Declared =>
               Vector.empty

            case Target.Names(imported) =>
               val locals = tree.localsAt(parsed, text, startOffset * 2)
                  .filterNot(_ == Completer.placeholder)
                  .map(Candidate(_, "local", "", 0))

               val global = if prefix.isEmpty then Vector.empty else named(Vector.empty, prefix)

               locals ++
               own.filter(definition => definition.container.isEmpty && definition.kind != "file").map(candidate(_, 1, where = false)) ++
               tree.symbols.keywords.map(Candidate(_, "keyword", "", 4)) ++
               global
                  .filter(definition => definition.container.isEmpty && (!definition.library || imported.contains(definition.name) || Completer.importable(definition.kind)))
                  .map(definition => candidate(definition, tierOf(definition, imported), where = true, imports = importPath(definition, imported, module)))

         Completer.rank(prefix, candidates, byName = target.isInstanceOf[Target.Members])

   private def named(own: Vector[Definition], prefix: String): Vector[Definition] =
      val names = index.toVector.flatMap(_.namesWhere(name => Completer.score(prefix, name) > 0))
         .sortBy(name => (-Completer.score(prefix, name), name.length, name))
         .take(Completer.scanned)

      own.filter(definition => Completer.score(prefix, definition.name) > 0) ++
      index.toVector.flatMap(index => names.flatMap(index.lookup(_, file)))

   private def tierOf(definition: Definition, imported: List[String]): Int =
      if imported.contains(definition.name) then 2
      else if !definition.library then 3
      else if tree.reachable(definition, file) then 5
      else 6

   private def importPath(definition: Definition, imported: List[String], module: List[String]): Option[Path] =
      val scope = tree.scopeOf(definition)
      Option.unless(definition.file == file || imported.contains(definition.name) || scope.isEmpty || scope == module)(definition.file)

   private def candidate(definition: Definition, tier: Int, where: Boolean, imports: Option[Path] = None): Candidate =
      val signature = definition.signature.map(found => if Completer.typed(definition.kind) then found else s"→ $found")
      val place = Option.when(where)(definition.container.getOrElse(tree.scopeOf(definition).mkString("::"))).filter(_.nonEmpty)
      val kind = if definition.kind == "file" then "module" else definition.kind

      Candidate(definition.name, kind, (signature.toList ++ place.toList).mkString("   "), tier, imports)

   private def declarations(own: Vector[Definition]): Declarations =
      index match
         case Some(index) => index.declarations(own, file)
         case None =>
            (name, container) =>
               own.filter(definition => definition.name == name && definition.container == container)
                  .map(definition => Declaration(definition.name, definition.kind, definition.container, definition.signature))
                  .toList

object Completer:

   val placeholder: String = "xideCompletion"

   private val shown = 100
   private val scanned = 300
   private val typed = Set("field", "constant", "local")
   private val importable = Set("class", "interface", "macro", "file")

   def score(prefix: String, name: String): Int =
      if prefix.isEmpty then 1
      else if name.startsWith(prefix) then 4
      else if name.regionMatches(true, 0, prefix, 0, prefix.length) then 3
      else if name.headOption.exists(_.toLower == prefix.head.toLower) && subsequence(prefix.toLowerCase, name.toLowerCase) then 2
      else 0

   private def subsequence(wanted: String, name: String): Boolean =
      var at = 0
      wanted.forall: char =>
         at = name.indexOf(char, at) + 1
         at > 0

   private def rank(prefix: String, candidates: Vector[Candidate], byName: Boolean): Vector[Completion] =
      candidates
         .filter(candidate => candidate.name != placeholder && score(prefix, candidate.name) > 0)
         .groupBy(candidate => if byName then candidate.name else s"${candidate.name} ${candidate.kind}")
         .values
         .map(_.minBy(_.tier))
         .toVector
         .sortBy(candidate => (-score(prefix, candidate.name), candidate.tier, candidate.name.startsWith("_"), candidate.name.toLowerCase, candidate.name))
         .take(shown)
         .map(candidate => Completion(candidate.name, candidate.kind, candidate.detail, candidate.imports))

final case class Completions(
   start: TextPosition,
   prefix: String,
   items: Vector[Completion],
   importing: (Path, String, String) => Option[TextEdit] = (_, _, _) => None,
)

final case class Completion(name: String, kind: String, detail: String, imports: Option[Path] = None)

private final case class Candidate(name: String, kind: String, detail: String, tier: Int, imports: Option[Path] = None)
