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
               .flatMap: value =>
                  val inference = Inference(text, declarations)
                  val name = text.substring(node.getStartByte / 2, node.getEndByte / 2)
                  inference.typeOf(value, 0).flatMap(inference.owner(_, name))

   def receivers(text: String, at: TextPosition, declarations: Declarations): List[String] =
      nodeAt(text, at): node =>
         node.getParent.toScala
            .filter(_.getType == "field_expression")
            .flatMap(_.getChildByFieldName("value").toScala)
            .map: value =>
               val inference = Inference(text, declarations)
               inference.typeOf(value, 0).fold(Nil)(inference.chain)
      .getOrElse(Nil)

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

   def bind(owner: Ty): Ty =
      if args.isEmpty then Ty.placeholders.get(name).flatMap(owner.args.lift).getOrElse(this)
      else copy(args = args.map(_.bind(owner)))

   def containers: List[String] = name match
      case "[]" => "[T]" :: args.headOption.map(element => s"[${element.name}]").toList
      case "()" => Nil
      case _ => List(name)

object Ty:

   val primitives: Set[String] = Set("i8", "i16", "i32", "i64", "i128", "isize", "u8", "u16", "u32", "u64", "u128", "usize", "f32", "f64", "bool", "char", "str")

   private val transparent = Set("Box", "Rc", "Arc", "Cow", "Ref", "RefMut", "MutexGuard", "RwLockReadGuard", "RwLockWriteGuard", "Pin", "ManuallyDrop")
   private val collections = Set("Vec", "VecDeque", "[]", "HashSet", "BTreeSet", "LinkedList", "BinaryHeap", "Option", "Iter", "IterMut", "IntoIter", "Iterator", "Range")
   private val placeholders = Map("T" -> 0, "K" -> 0, "V" -> 1, "E" -> 1, "U" -> 1)

   def of(name: String, args: Option[Ty]*): Ty =
      Ty(name, args.toList.flatten)

   def parse(raw: String): Option[Ty] =
      val text = raw.trim

      if text.isEmpty then None
      else if text.startsWith("&") then parse(text.drop(1).trim.replaceFirst("""^'\w+\s*""", "").replaceFirst("""^mut\s+""", ""))
      else if text.startsWith("*const ") || text.startsWith("*mut ") then parse(text.dropWhile(_ != ' '))
      else if text.startsWith("dyn ") || text.startsWith("impl ") then parse(text.dropWhile(_ != ' ').takeWhile(_ != '+'))
      else if text.startsWith("[") then
         split(text.drop(1).stripSuffix("]"), ';').headOption.flatMap(parse).map(element => Ty("[]", List(element)))
      else if text.startsWith("(") then
         val parts = split(text.drop(1).stripSuffix(")"), ',').map(parse)
         Option.when(parts.nonEmpty && parts.forall(_.isDefined))(Ty("()", parts.flatten))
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
   private val suffix = """(i8|i16|i32|i64|i128|isize|u8|u16|u32|u64|u128|usize|f32|f64)$""".r
   private val comparisons = Set("==", "!=", "<", ">", "<=", ">=", "&&", "||")
   private val statements = Set("expression_statement", "let_declaration", "empty_statement", "line_comment", "block_comment", "attribute_item")

   def typeOf(node: Node, depth: Int): Option[Ty] =
      if depth > limit then None
      else node.getType match
         case "self" => selfType(node)
         case "identifier" => binding(node, depth)
         case "field_expression" =>
            for
               owner <- child(node, "value").flatMap(typeOf(_, depth + 1))
               name  <- child(node, "field").map(textOf)
               found <- field(owner, name, node)
            yield found
         case "call_expression" => call(node, depth)
         case "struct_expression" => child(node, "name").flatMap(name => named(textOf(name), node))
         case "reference_expression" | "parenthesized_expression" | "unary_expression" | "await_expression" =>
            node.getNamedChildren.asScala.lastOption.flatMap(typeOf(_, depth + 1))
         case "try_expression" => node.getNamedChildren.asScala.headOption.flatMap(typeOf(_, depth + 1)).flatMap(_.inner)
         case "index_expression" =>
            val indexed = node.getNamedChildren.asScala.headOption.flatMap(typeOf(_, depth + 1))
            if node.getNamedChildren.asScala.lift(1).exists(_.getType == "range_expression") then indexed.map(ty => Ty("[]", ty.element.toList))
            else indexed.flatMap(_.element)
         case "type_cast_expression" => child(node, "type").flatMap(ty => named(textOf(ty), node))
         case "scoped_identifier" => path(node)
         case "integer_literal" | "float_literal" => suffix.findFirstIn(textOf(node)).map(Ty(_, Nil))
         case "string_literal" | "raw_string_literal" => Some(Ty("str", Nil))
         case "boolean_literal" => Some(Ty("bool", Nil))
         case "char_literal" => Some(Ty("char", Nil))
         case "binary_expression" => binary(node, depth)
         case "range_expression" => Some(Ty.of("Range", node.getNamedChildren.asScala.iterator.flatMap(typeOf(_, depth + 1)).nextOption()))
         case "array_expression" => Some(Ty.of("[]", node.getNamedChildren.asScala.headOption.flatMap(typeOf(_, depth + 1))))
         case "tuple_expression" =>
            val parts = node.getNamedChildren.asScala.toList.map(typeOf(_, depth + 1))
            Option.when(parts.forall(_.isDefined))(Ty("()", parts.flatten))
         case "macro_invocation" =>
            child(node, "macro").map(textOf).collect:
               case "vec" => Ty("Vec", Nil)
               case "format" => Ty("String", Nil)
         case "block" | "unsafe_block" | "async_block" => last(node, depth)
         case "if_expression" => child(node, "consequence").flatMap(typeOf(_, depth + 1))
         case "match_expression" =>
            child(node, "body").toList.flatMap(_.getNamedChildren.asScala)
               .filter(_.getType == "match_arm")
               .flatMap(arm => child(arm, "value"))
               .iterator.flatMap(typeOf(_, depth + 1)).nextOption()
         case "closure_expression" => child(node, "body").flatMap(typeOf(_, depth + 1))
         case _ => None

   def owner(ty: Ty, name: String): Option[String] =
      derefs(ty).flatMap(each => each.containers.find(container => declarations.find(name, Some(container)).nonEmpty)).nextOption()
         .orElse(iterating(ty).filter(_ => declarations.find(name, Some("Iterator")).nonEmpty).map(_ => "Iterator"))
         .orElse(ty.containers.headOption)

   def chain(ty: Ty): List[String] =
      (derefs(ty).flatMap(_.containers).toList ++ iterating(ty).map(_ => "Iterator").toList).distinct

   private def last(block: Node, depth: Int): Option[Ty] =
      block.getNamedChildren.asScala.lastOption.filterNot(node => statements(node.getType) || node.getType.endsWith("_item")).flatMap(typeOf(_, depth + 1))

   private def binary(node: Node, depth: Int): Option[Ty] =
      if child(node, "operator").map(textOf).exists(comparisons) then Some(Ty("bool", Nil))
      else
         val left = child(node, "left").flatMap(typeOf(_, depth + 1))
         lazy val right = child(node, "right").flatMap(typeOf(_, depth + 1))

         left match
            case Some(ty) if Ty.primitives(ty.name) => right.filterNot(ty => Ty.primitives(ty.name)).orElse(left)
            case Some(_) => left
            case None => right

   private def field(owner: Ty, name: String, at: Node): Option[Ty] =
      name.toIntOption match
         case Some(index) if owner.name == "()" => owner.args.lift(index)
         case Some(index) => tupleField(owner, index, at)
         case None => member(owner, name)

   private def tupleField(owner: Ty, index: Int, at: Node): Option[Ty] =
      ancestors(at).toList.lastOption.flatMap: root =>
         root.getNamedChildren.asScala.iterator
            .filter(item => item.getType == "struct_item" && child(item, "name").map(textOf).contains(owner.name))
            .flatMap(item => child(item, "body"))
            .filter(_.getType == "ordered_field_declaration_list")
            .flatMap(_.getChildrenByFieldName("type").asScala.lift(index))
            .nextOption()
            .flatMap(ty => named(textOf(ty), ty))
            .map(_.bind(owner))

   private def call(node: Node, depth: Int): Option[Ty] =
      child(node, "function").flatMap: function =>
         function.getType match
            case "identifier" => constructor(textOf(function), node, depth)
            case "generic_function" =>
               val turbofish = child(function, "type_arguments").flatMap(_.getNamedChildren.asScala.headOption).flatMap(ty => named(textOf(ty), ty))

               child(function, "function").flatMap: inner =>
                  inner.getType match
                     case "field_expression" =>
                        child(inner, "field").map(textOf) match
                           case Some("collect" | "sum" | "product" | "into") if turbofish.isDefined => turbofish
                           case Some("parse") => turbofish.map(ty => Ty("Result", List(ty)))
                           case _ => method(inner, node, depth)
                     case "identifier" => constructor(textOf(inner), node, depth)
                     case "scoped_identifier" => path(inner)
                     case _ => None
            case "scoped_identifier" => path(function)
            case "field_expression" => method(function, node, depth)
            case _ => None

   private def method(function: Node, call: Node, depth: Int): Option[Ty] =
      child(function, "field").map(textOf).flatMap: name =>
         child(function, "value").flatMap(typeOf(_, depth + 1)) match
            case Some(owner) =>
               builtin(owner, name, call, depth)
                  .orElse(member(owner, name))
                  .orElse(iterating(owner).filter(_ != owner).flatMap(builtin(_, name, call, depth)))
            case None =>
               Option.when(name == "iter" || name == "iter_mut" || name == "into_iter")(Ty("Iterator", Nil))

   private def constructor(name: String, call: Node, depth: Int): Option[Ty] =
      free(name, call).orElse:
         name match
            case "Some" => Some(Ty.of("Option", argument(call, 0, depth)))
            case "Ok" => Some(Ty.of("Result", argument(call, 0, depth)))
            case _ if name.headOption.exists(_.isUpper) => Some(Ty(name, Nil))
            case _ => None

   private def argument(call: Node, index: Int, depth: Int): Option[Ty] =
      arguments(call).lift(index).flatMap(typeOf(_, depth + 1))

   private def arguments(call: Node): List[Node] =
      child(call, "arguments").toList.flatMap(_.getNamedChildren.asScala).filterNot(_.getType.endsWith("comment"))

   private def path(node: Node): Option[Ty] =
      for
         owner  <- child(node, "path").flatMap(prefix => named(textOf(prefix), node))
         name   <- child(node, "name").map(textOf)
         result <- member(owner, name).orElse(Option.when(name.headOption.exists(_.isUpper))(owner))
      yield result

   private def builtin(owner: Ty, name: String, call: Node, depth: Int): Option[Ty] =
      lazy val element = owner.element
      lazy val result = argument(call, 0, depth)

      owner.name match
         case "Iterator" => iterator(owner, name, call, depth)
         case "Option" | "Result" if name == "map" => Some(Ty(owner.name, result.toList ++ owner.args.drop(1)))
         case "Option" | "Result" if name == "and_then" => result
         case "Option" if name == "ok_or" || name == "ok_or_else" => Some(Ty("Result", owner.args))
         case "Result" if name == "map_err" => Some(Ty("Result", owner.args.take(1)))
         case "Result" if name == "ok" => Some(Ty.of("Option", owner.args.headOption))
         case "Result" if name == "err" => Some(Ty.of("Option", owner.args.lift(1)))
         case "HashMap" | "BTreeMap" =>
            name match
               case "get" | "get_mut" | "remove" => Some(Ty.of("Option", owner.args.lift(1)))
               case "iter" | "iter_mut" | "into_iter" | "drain" => Some(Ty("Iterator", List(Ty("()", owner.args.take(2)))))
               case "keys" | "into_keys" => Some(Ty.of("Iterator", owner.args.headOption))
               case "values" | "values_mut" | "into_values" => Some(Ty.of("Iterator", owner.args.lift(1)))
               case "len" => Some(Ty("usize", Nil))
               case "contains_key" | "is_empty" => Some(Ty("bool", Nil))
               case _ => None
         case "Mutex" | "RwLock" if name == "lock" || name == "read" || name == "write" => Some(Ty.of("Result", owner.args.headOption))
         case "RefCell" if name == "borrow" || name == "borrow_mut" => owner.args.headOption
         case "str" | "String" if Set("to_owned", "to_string", "to_uppercase", "to_lowercase", "replace")(name) => Some(Ty("String", Nil))
         case "str" | "String" =>
            name match
               case "chars" => Some(Ty("Iterator", List(Ty("char", Nil))))
               case "bytes" => Some(Ty("Iterator", List(Ty("u8", Nil))))
               case "lines" | "split" | "split_whitespace" | "split_terminator" | "rsplit" => Some(Ty("Iterator", List(Ty("str", Nil))))
               case "trim" | "trim_start" | "trim_end" | "as_str" => Some(Ty("str", Nil))
               case "len" => Some(Ty("usize", Nil))
               case _ => None
         case _ =>
            name match
               case "unwrap" | "expect" | "unwrap_or" | "unwrap_or_default" | "unwrap_or_else" | "unwrap_unchecked" => owner.inner
               case "clone" | "to_owned" | "as_ref" | "as_mut" | "cloned" | "copied" => Some(owner)
               case "to_string" => Some(Ty("String", Nil))
               case "is_some" | "is_none" | "is_ok" | "is_err" | "is_empty" | "contains" | "is_some_and" | "is_none_or" => Some(Ty("bool", Nil))
               case "iter" | "iter_mut" | "into_iter" | "drain" if element.isDefined => Some(Ty.of("Iterator", element))
               case "windows" | "chunks" | "chunks_exact" | "chunks_mut" if element.isDefined => Some(Ty("Iterator", List(Ty.of("[]", element))))
               case "to_vec" if element.isDefined => Some(Ty.of("Vec", element))
               case "len" if element.isDefined => Some(Ty("usize", Nil))
               case "get" | "get_mut" | "first" | "last" | "pop" | "first_mut" | "last_mut" if element.isDefined && owner.name != "Option" =>
                  Some(Ty.of("Option", element))
               case _ => None

   private def iterator(owner: Ty, name: String, call: Node, depth: Int): Option[Ty] =
      val element = owner.args.headOption
      lazy val result = argument(call, 0, depth)

      name match
         case "map" => Some(Ty.of("Iterator", result))
         case "filter_map" | "map_while" => Some(Ty.of("Iterator", result.flatMap(_.inner)))
         case "flat_map" => Some(Ty.of("Iterator", result.flatMap(ty => ty.element.orElse(iterating(ty).flatMap(_.args.headOption)))))
         case "flatten" => Some(Ty.of("Iterator", element.flatMap(_.element)))
         case "filter" | "skip" | "take" | "rev" | "skip_while" | "take_while" | "step_by" | "chain" | "peekable" | "inspect" | "fuse" | "cycle" | "by_ref" | "cloned" | "copied" | "into_iter" | "iter" =>
            Some(owner)
         case "enumerate" => Some(Ty("Iterator", List(Ty("()", Ty("usize", Nil) :: element.toList))))
         case "zip" =>
            val other = result.flatMap(ty => ty.element.orElse(iterating(ty).flatMap(_.args.headOption)))
            Some(Ty("Iterator", List(Ty("()", element.toList ++ other.toList))))
         case "next" | "last" | "nth" | "find" | "min" | "max" | "min_by" | "max_by" | "min_by_key" | "max_by_key" | "reduce" | "next_back" =>
            Some(Ty.of("Option", element))
         case "position" => Some(Ty("Option", List(Ty("usize", Nil))))
         case "collect" => Some(Ty.of("Vec", element))
         case "sum" | "product" => element
         case "count" => Some(Ty("usize", Nil))
         case "any" | "all" => Some(Ty("bool", Nil))
         case "fold" => result
         case _ => None

   private def iterating(ty: Ty): Option[Ty] =
      if ty.name == "Iterator" then Some(ty)
      else if ty.name == "Iter" || ty.name == "IterMut" || ty.name == "IntoIter" then Some(Ty("Iterator", ty.args.lastOption.toList))
      else
         ty.containers.iterator
            .flatMap(container => declarations.find("Item", Some(container)))
            .flatMap(_.signature)
            .nextOption()
            .flatMap(Ty.parse)
            .map(item => Ty("Iterator", List(item.bind(ty))))

   private def member(owner: Ty, name: String): Option[Ty] =
      derefs(owner).map(direct(_, name)).find(_.isDefined).flatten.flatten

   private def direct(owner: Ty, name: String): Option[Option[Ty]] =
      owner.containers.iterator.map(container => declarations.find(name, Some(container))).find(_.nonEmpty).map: found =>
         found.flatMap(_.signature).headOption.flatMap(Ty.parse).map(ty => alias(ty.replace("Self", owner).bind(owner)))

   private def derefs(ty: Ty): Iterator[Ty] =
      Iterator.iterate(Option(ty))(_.flatMap(target)).takeWhile(_.isDefined).flatten.take(4)

   private def target(ty: Ty): Option[Ty] =
      val mine = declarations.find(ty.name, None).exists(declaration => !declaration.library && declaration.kind == "class")

      ty.containers.iterator
         .flatMap(container => declarations.find("Target", Some(container)))
         .filter(declaration => !mine || !declaration.library)
         .flatMap(_.signature)
         .nextOption()
         .flatMap(Ty.parse)
         .map(_.bind(ty))
         .filter(_ != ty)

   private def free(name: String, at: Node): Option[Ty] =
      declarations.find(name, None).flatMap(_.signature).headOption.flatMap(signature => named(signature, at))

   private def named(signature: String, at: Node): Option[Ty] =
      Ty.parse(signature).flatMap: ty =>
         val owned = selfType(at).fold(ty)(ty.replace("Self", _))
         if owned.name == "Self" then None else bound(owned.name, at).orElse(Some(alias(owned)))

   private def alias(ty: Ty): Ty =
      val found = declarations.find(ty.name, None).filter(declaration => declaration.kind == "class" || declaration.kind == "interface")
      val targets = found.map(_.signature.flatMap(Ty.parse)).distinct

      targets match
         case List(Some(target)) if target.name != ty.name => target.bind(ty)
         case _ => ty

   private def binding(node: Node, depth: Int): Option[Ty] =
      val name = textOf(node)
      val start = node.getStartByte

      def search(scope: Node): Option[Option[Ty]] =
         scope.getType match
            case "block" =>
               scope.getNamedChildren.asScala.reverseIterator
                  .filter(statement => statement.getType == "let_declaration" && statement.getEndByte <= start)
                  .find(statement => child(statement, "pattern").exists(binds(_, name)))
                  .map: statement =>
                     child(statement, "type").flatMap(ty => named(textOf(ty), statement))
                        .orElse(child(statement, "value").flatMap(value => unpack(child(statement, "pattern").get, value, name, depth)))
            case "function_item" =>
               child(scope, "parameters").toList.flatMap(_.getNamedChildren.asScala)
                  .find(parameter => parameter.getType == "parameter" && child(parameter, "pattern").exists(binds(_, name)))
                  .map(parameter => child(parameter, "type").flatMap(ty => named(textOf(ty), parameter)))
            case "closure_expression" => closure(scope, name, depth)
            case "for_expression" if child(scope, "pattern").exists(binds(_, name)) && child(scope, "body").exists(_.getStartByte <= start) =>
               Some:
                  for
                     pattern <- child(scope, "pattern")
                     ty      <- child(scope, "value").flatMap(typeOf(_, depth + 1))
                     each    <- ty.element.orElse(iterating(ty).flatMap(_.args.headOption))
                     found   <- project(pattern, each, name)
                  yield found
            case "let_condition" if child(scope, "pattern").exists(binds(_, name)) =>
               Some(child(scope, "value").flatMap(value => unpack(child(scope, "pattern").get, value, name, depth)))
            case "match_arm" =>
               child(scope, "pattern").flatMap(_.getNamedChildren.asScala.headOption).filter(binds(_, name)).map: pattern =>
                  scope.getParent.toScala.flatMap(_.getParent.toScala).flatMap(child(_, "value")).flatMap(unpack(pattern, _, name, depth))
            case "if_expression" | "while_expression" => conditions(scope, name, start, depth)
            case _ => None

      Iterator.iterate(node.getParent.toScala)(_.flatMap(_.getParent.toScala))
         .takeWhile(_.isDefined)
         .flatten
         .flatMap(search)
         .nextOption()
         .getOrElse(free(name, node).orElse(Option.when(name.headOption.exists(_.isUpper))(Ty(name, Nil))))

   private def closure(scope: Node, name: String, depth: Int): Option[Option[Ty]] =
      val parameters = child(scope, "parameters").toList.flatMap(_.getNamedChildren.asScala).zipWithIndex

      parameters.find((parameter, _) => binds(parameter, name)).map: (parameter, index) =>
         if parameter.getType == "parameter" then
            child(parameter, "type").flatMap(ty => named(textOf(ty), parameter))
               .orElse(child(parameter, "pattern").flatMap(pattern => context(scope, depth).lift(index).flatMap(project(pattern, _, name))))
         else context(scope, depth).lift(index).flatMap(project(parameter, _, name))

   private def context(closure: Node, depth: Int): List[Ty] =
      val call = closure.getParent.toScala.filter(_.getType == "arguments").flatMap(_.getParent.toScala).filter(_.getType == "call_expression")
      val function = call.flatMap(child(_, "function")).filter(_.getType == "field_expression")

      val found =
         for
            call     <- call
            function <- function
            name     <- child(function, "field").map(textOf)
            owner    <- child(function, "value").flatMap(typeOf(_, depth + 1))
         yield
            val position = arguments(call).indexWhere(_.getStartByte == closure.getStartByte)
            val each = iterating(owner).filter(_ => owner.element.isEmpty || owner.name == "Iterator").flatMap(_.args.headOption)
               .orElse(if owner.name == "Option" || owner.name == "Result" then owner.inner else owner.element)

            name match
               case "fold" => argument(call, 0, depth).toList ++ each.toList
               case "map_err" if owner.name == "Result" => owner.args.lift(1).toList
               case "max_by" | "min_by" | "sort_by" | "sort_unstable_by" => each.toList ++ each.toList
               case "map_or" | "map_or_else" if position == 1 => each.toList
               case _ if position == 0 => each.toList
               case _ => Nil

      found.getOrElse(Nil)

   private def conditions(scope: Node, name: String, start: Int, depth: Int): Option[Option[Ty]] =
      child(scope, "condition").flatMap: condition =>
         (condition :: condition.getNamedChildren.asScala.toList)
            .filter(node => node.getType == "let_condition" && node.getEndByte <= start)
            .find(node => child(node, "pattern").exists(binds(_, name)))
            .map(node => child(node, "value").flatMap(value => unpack(child(node, "pattern").get, value, name, depth)))

   private def unpack(pattern: Node, value: Node, name: String, depth: Int): Option[Ty] =
      typeOf(value, depth + 1).flatMap(project(pattern, _, name))

   private def project(pattern: Node, ty: Ty, name: String): Option[Ty] =
      pattern.getType match
         case "identifier" => Option.when(textOf(pattern) == name)(ty)
         case "mut_pattern" | "ref_pattern" | "reference_pattern" | "captured_pattern" | "parameter" =>
            pattern.getNamedChildren.asScala.find(binds(_, name)).flatMap(project(_, ty, name))
         case "tuple_pattern" if ty.name == "()" =>
            pattern.getNamedChildren.asScala.toList.zipWithIndex
               .find((part, _) => binds(part, name))
               .flatMap((part, index) => ty.args.lift(index).flatMap(project(part, _, name)))
         case "tuple_struct_pattern" =>
            val inside = child(pattern, "type").map(textOf).map(_.split("::").last) match
               case Some("Some" | "Ok") => ty.inner
               case Some("Err") => ty.args.lift(1)
               case _ => None

            inside.flatMap: inner =>
               parts(pattern).find(binds(_, name)).flatMap(project(_, inner, name))
         case _ => None

   private def binds(pattern: Node, name: String): Boolean =
      pattern.getType match
         case "identifier" => textOf(pattern) == name
         case "mut_pattern" | "ref_pattern" | "reference_pattern" | "captured_pattern" | "tuple_pattern" | "slice_pattern" =>
            pattern.getNamedChildren.asScala.exists(binds(_, name))
         case "parameter" => child(pattern, "pattern").exists(binds(_, name))
         case "tuple_struct_pattern" => parts(pattern).exists(binds(_, name))
         case _ => false

   private def parts(pattern: Node): List[Node] =
      pattern.getNamedChildren.asScala.toList.zipWithIndex.collect:
         case (part, i) if pattern.getFieldNameForNamedChild(i) != "type" => part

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
