package org.xast.xide.rust_file_plugin

import scala.jdk.CollectionConverters.*
import scala.jdk.OptionConverters.*
import scala.util.Using

import io.github.treesitter.jtreesitter.{InputEncoding, Node, Parser, Point}

import org.xast.xide.core.diagnostic.TextPosition
import org.xast.xide.plugin.Declarations
import org.xast.xide.ui.syntax.SyntaxLanguage

object RustTypes:

   def receiver(text: String, at: TextPosition, declarations: Declarations): Option[String] =
      Option.when(afterDot(text, at))(()).flatMap: _ =>
         nodeAt(text, at): node =>
            node.getParent.toScala
               .filter(_.getType == "field_expression")
               .flatMap(_.getChildByFieldName("value").toScala)
               .flatMap(Inference(text, declarations).typeOf(_, 0))
               .map(_.name)

   def selfAt(text: String, at: TextPosition): Option[String] =
      nodeAt(text, at)(node => Inference(text, (_, _) => Nil).selfType(node).map(_.name))

   def afterDot(text: String, at: TextPosition): Boolean =
      val start = Iterator.iterate(0)(i => text.indexOf('\n', i) + 1).drop(at.line).next() + at.column
      text.take(start).reverseIterator.find(!_.isWhitespace).contains('.')

   private def nodeAt[A](text: String, at: TextPosition)(use: Node => Option[A]): Option[A] =
      SyntaxLanguage.of(RustLanguage).flatMap: syntax =>
         Using.resource(Parser(syntax.language)): parser =>
            parser.parse(RustSymbols.normalize(text), InputEncoding.UTF_16LE).toScala.flatMap: tree =>
               Using.resource(tree): tree =>
                  val point = Point(at.line, at.column * 2)
                  tree.getRootNode.getNamedDescendant(point, point).toScala.flatMap(use)

final case class Ty(name: String, args: List[Ty]):

   def inner: Option[Ty] =
      Option.when(name == "Option" || name == "Result")(args.headOption).flatten

   def element: Option[Ty] =
      Option.when(Ty.collections(name))(args.headOption).flatten

   def replace(from: String, to: Ty): Ty =
      if name == from then to else copy(args = args.map(_.replace(from, to)))

object Ty:

   private val transparent = Set("Box", "Rc", "Arc", "Cow", "Ref", "RefMut", "MutexGuard", "RwLockReadGuard", "RwLockWriteGuard", "Pin", "ManuallyDrop")
   private val collections = Set("Vec", "VecDeque", "[]", "HashSet", "BTreeSet", "LinkedList", "BinaryHeap", "Option", "Iter", "IterMut", "IntoIter")

   def parse(raw: String): Option[Ty] =
      val text = raw.trim

      if text.isEmpty then None
      else if text.startsWith("&") then parse(text.drop(1).trim.replaceFirst("""^'\w+\s*""", "").replaceFirst("""^mut\s+""", ""))
      else if text.startsWith("*const ") || text.startsWith("*mut ") then parse(text.dropWhile(_ != ' '))
      else if text.startsWith("dyn ") || text.startsWith("impl ") then parse(text.dropWhile(_ != ' ').takeWhile(_ != '+'))
      else if text.startsWith("[") then
         split(text.drop(1).stripSuffix("]"), ';').headOption.flatMap(parse).map(element => Ty("[]", List(element)))
      else if text.startsWith("(") then None
      else
         val open = text.indexOf('<')
         val name = (if open < 0 then text else text.take(open)).split("::").last.trim
         val args =
            if open < 0 then Nil
            else split(text.substring(open + 1, Math.max(open + 1, text.lastIndexOf('>'))), ',')
               .filterNot(_.trim.startsWith("'"))
               .flatMap(arg => parse(arg.split('=').last))

         Option.when(name.nonEmpty && (name.head.isLetter || name.head == '_'))(unwrap(Ty(name, args)))

   private def unwrap(ty: Ty): Ty =
      if transparent(ty.name) && ty.args.nonEmpty then unwrap(ty.args.head) else ty

   private def split(text: String, separator: Char): List[String] =
      val parts = List.newBuilder[String]
      var depth = 0
      var start = 0

      text.indices.foreach: i =>
         text(i) match
            case '<' | '(' | '[' => depth += 1
            case '>' | ')' | ']' => depth -= 1
            case c if c == separator && depth == 0 =>
               parts += text.substring(start, i)
               start = i + 1
            case _ => ()

      (parts += text.substring(start)).result().filter(_.trim.nonEmpty)

private final class Inference(text: String, declarations: Declarations):

   private val limit = 16

   def typeOf(node: Node, depth: Int): Option[Ty] =
      if depth > limit then None
      else node.getType match
         case "self" => selfType(node)
         case "identifier" => binding(node, depth)
         case "field_expression" =>
            for
               owner <- child(node, "value").flatMap(typeOf(_, depth + 1))
               name  <- child(node, "field").map(textOf)
               found <- member(owner, name)
            yield found
         case "call_expression" => call(node, depth)
         case "struct_expression" => child(node, "name").flatMap(name => named(textOf(name), node))
         case "reference_expression" | "parenthesized_expression" | "unary_expression" | "await_expression" =>
            node.getNamedChildren.asScala.lastOption.flatMap(typeOf(_, depth + 1))
         case "try_expression" => node.getNamedChildren.asScala.headOption.flatMap(typeOf(_, depth + 1)).flatMap(_.inner)
         case "index_expression" => node.getNamedChildren.asScala.headOption.flatMap(typeOf(_, depth + 1)).flatMap(_.element)
         case "type_cast_expression" => child(node, "type").flatMap(ty => named(textOf(ty), node))
         case "scoped_identifier" => path(node)
         case _ => None

   private def call(node: Node, depth: Int): Option[Ty] =
      child(node, "function").flatMap: function =>
         function.getType match
            case "identifier" => free(textOf(function), node)
            case "generic_function" => child(function, "function").flatMap(inner => free(textOf(inner), node))
            case "scoped_identifier" => path(function)
            case "field_expression" =>
               for
                  owner  <- child(function, "value").flatMap(typeOf(_, depth + 1))
                  name   <- child(function, "field").map(textOf)
                  result <- builtin(owner, name).orElse(member(owner, name))
               yield result
            case _ => None

   private def path(node: Node): Option[Ty] =
      for
         owner  <- child(node, "path").flatMap(prefix => named(textOf(prefix), node))
         name   <- child(node, "name").map(textOf)
         result <- member(owner, name).orElse(Option.when(name.headOption.exists(_.isUpper))(owner))
      yield result

   private def builtin(owner: Ty, name: String): Option[Ty] = name match
      case "unwrap" | "expect" | "unwrap_or" | "unwrap_or_default" | "unwrap_or_else" | "unwrap_unchecked" => owner.inner
      case "clone" | "to_owned" | "as_ref" | "as_mut" | "iter" | "iter_mut" | "into_iter" | "drain" => Some(owner)
      case "get" | "get_mut" | "first" | "last" | "pop" | "first_mut" | "last_mut" if owner.element.isDefined =>
         owner.element.map(element => Ty("Option", List(element)))
      case "get" | "get_mut" if owner.name == "HashMap" || owner.name == "BTreeMap" =>
         owner.args.lift(1).map(value => Ty("Option", List(value)))
      case "lock" | "read" | "write" if owner.name == "Mutex" || owner.name == "RwLock" =>
         owner.args.headOption.map(value => Ty("Result", List(value)))
      case "borrow" | "borrow_mut" if owner.name == "RefCell" => owner.args.headOption
      case "ok" if owner.name == "Result" => owner.args.headOption.map(value => Ty("Option", List(value)))
      case _ => None

   private def member(owner: Ty, name: String): Option[Ty] =
      declarations.find(name, Some(owner.name))
         .flatMap(_.signature)
         .headOption
         .flatMap(Ty.parse)
         .map(_.replace("Self", owner))

   private def free(name: String, at: Node): Option[Ty] =
      declarations.find(name, None).flatMap(_.signature).headOption.flatMap(signature => named(signature, at))

   private def named(signature: String, at: Node): Option[Ty] =
      Ty.parse(signature).flatMap: ty =>
         val owned = selfType(at).fold(ty)(ty.replace("Self", _))
         if owned.name == "Self" then None else bound(owned.name, at).orElse(Some(owned))

   private def binding(node: Node, depth: Int): Option[Ty] =
      val name = textOf(node)
      val start = node.getStartByte

      def search(scope: Node): Option[Ty] =
         scope.getType match
            case "block" =>
               scope.getNamedChildren.asScala.reverseIterator
                  .filter(statement => statement.getType == "let_declaration" && statement.getEndByte <= start)
                  .find(statement => child(statement, "pattern").exists(binds(_, name)))
                  .flatMap: statement =>
                     child(statement, "type").flatMap(ty => named(textOf(ty), statement))
                        .orElse(child(statement, "value").flatMap(value => unpack(child(statement, "pattern").get, value, depth)))
            case "function_item" | "closure_expression" =>
               child(scope, "parameters").toList.flatMap(_.getNamedChildren.asScala)
                  .find(parameter => parameter.getType == "parameter" && child(parameter, "pattern").exists(binds(_, name)))
                  .flatMap(parameter => child(parameter, "type").flatMap(ty => named(textOf(ty), parameter)))
            case "for_expression" if child(scope, "pattern").exists(binds(_, name)) && child(scope, "body").exists(_.getStartByte <= start) =>
               child(scope, "value").flatMap(typeOf(_, depth + 1)).flatMap(_.element)
            case "let_condition" if child(scope, "pattern").exists(binds(_, name)) =>
               child(scope, "value").flatMap(value => unpack(child(scope, "pattern").get, value, depth))
            case "match_arm" =>
               for
                  pattern <- child(scope, "pattern").flatMap(_.getNamedChildren.asScala.headOption)
                  if binds(pattern, name)
                  matched <- scope.getParent.toScala.flatMap(_.getParent.toScala).flatMap(child(_, "value"))
                  found   <- unpack(pattern, matched, depth)
               yield found
            case _ => None

      Iterator.iterate(node.getParent.toScala)(_.flatMap(_.getParent.toScala))
         .takeWhile(_.isDefined)
         .flatten
         .flatMap(scope => search(scope).iterator ++ conditions(scope, name, start, depth).iterator)
         .nextOption()
         .orElse(free(name, node))

   private def conditions(scope: Node, name: String, start: Int, depth: Int): Option[Ty] =
      Option.when(scope.getType == "if_expression" || scope.getType == "while_expression")(()).flatMap: _ =>
         child(scope, "condition").flatMap: condition =>
            (condition :: condition.getNamedChildren.asScala.toList)
               .filter(node => node.getType == "let_condition" && node.getEndByte <= start)
               .find(node => child(node, "pattern").exists(binds(_, name)))
               .flatMap(node => child(node, "value").flatMap(value => unpack(child(node, "pattern").get, value, depth)))

   private def unpack(pattern: Node, value: Node, depth: Int): Option[Ty] =
      typeOf(value, depth + 1).flatMap: ty =>
         pattern.getType match
            case "tuple_struct_pattern" =>
               child(pattern, "type").map(textOf).map(_.split("::").last) match
                  case Some("Some" | "Ok") => ty.inner
                  case Some("Err") => ty.args.lift(1)
                  case _ => None
            case "identifier" | "mut_pattern" | "ref_pattern" => Some(ty)
            case _ => None

   private def binds(pattern: Node, name: String): Boolean =
      pattern.getType match
         case "identifier" => textOf(pattern) == name
         case "mut_pattern" | "ref_pattern" => pattern.getNamedChildren.asScala.exists(binds(_, name))
         case "tuple_struct_pattern" =>
            pattern.getNamedChildren.asScala.toList.zipWithIndex.exists: (part, i) =>
               pattern.getFieldNameForNamedChild(i) != "type" && binds(part, name)
         case _ => false

   def selfType(node: Node): Option[Ty] =
      ancestors(node).find(scope => scope.getType == "impl_item" || scope.getType == "trait_item").flatMap: scope =>
         if scope.getType == "impl_item" then child(scope, "type").flatMap(ty => Ty.parse(textOf(ty)))
         else child(scope, "name").map(name => Ty(textOf(name), Nil))

   private def bound(name: String, at: Node): Option[Ty] =
      ancestors(at)
         .flatMap(scope => child(scope, "type_parameters").toList.flatMap(_.getNamedChildren.asScala))
         .find(parameter => parameter.getType == "type_parameter" && child(parameter, "name").map(textOf).contains(name))
         .flatMap(parameter => child(parameter, "bounds"))
         .flatMap(_.getNamedChildren.asScala.headOption)
         .flatMap(trait_ => Ty.parse(textOf(trait_)))

   private def ancestors(node: Node): Iterator[Node] =
      Iterator.iterate(node.getParent.toScala)(_.flatMap(_.getParent.toScala)).takeWhile(_.isDefined).flatten

   private def child(node: Node, field: String): Option[Node] =
      node.getChildByFieldName(field).toScala

   private def textOf(node: Node): String =
      text.substring(node.getStartByte / 2, node.getEndByte / 2)
