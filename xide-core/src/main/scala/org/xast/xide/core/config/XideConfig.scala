package org.xast.xide.core.config

import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

import com.moandjiezana.toml.Toml

final case class XideConfig(sections: Map[String, Map[String, ConfigField]]):

   def section(name: String): Map[String, ConfigField] =
      sections.getOrElse(name, Map.empty)

   def field(section: String, name: String): Option[ConfigField] =
      this.section(section).get(name)

   def string(section: String, name: String): Option[String] =
      field(section, name)
         .map(_.value)
         .collect { case ConfigValue.Text(value) => value }

   def boolean(section: String, name: String): Option[Boolean] =
      field(section, name)
         .map(_.value)
         .collect { case ConfigValue.Bool(value) => value }

   def int(section: String, name: String): Option[Long] =
      field(section, name)
         .map(_.value)
         .collect { case ConfigValue.Integer(value) => value }

   def float(section: String, name: String): Option[Double] =
      field(section, name)
         .map(_.value)
         .collect { case ConfigValue.Real(value) => value }

   def strings(section: String, name: String): Option[List[String]] =
      field(section, name)
         .map(_.value)
         .collect { case ConfigValue.Texts(values) => values }

   def updated(section: String, name: String, field: Option[ConfigField]): XideConfig =
      val records = field.fold(this.section(section) - name)(this.section(section).updated(name, _))
      XideConfig(if records.isEmpty then sections - section else sections.updated(section, records))

   def render: String =
      sections.toList.sortBy(_._1).map: (section, records) =>
         val lines = records.toList.sortBy(_._1).map: (name, field) =>
            val description = Option.when(field.description.nonEmpty)(s"description = ${XideConfig.quote(field.description)}, ")
            s"${XideConfig.key(name)} = { ${description.getOrElse("")}value = ${XideConfig.literal(field.value)} }"

         (s"[config.${XideConfig.key(section)}]" :: lines).mkString("\n")
      .mkString("\n\n")

final case class ConfigField(description: String, value: ConfigValue)

enum ConfigValue:
   case Text(value: String)
   case Bool(value: Boolean)
   case Integer(value: Long)
   case Real(value: Double)
   case Texts(values: List[String])

object XideConfig:

   final val fileName: String = "xide.toml"
   final val folderName: String = "Xide"

   val empty: XideConfig = XideConfig(Map.empty)

   def merge(original: String, config: XideConfig): String =
      val header = """^\s*\[\[?\s*("?)([^".\]]+)\1\s*[.\]].*""".r
      val kept = List.newBuilder[String]
      var inConfig = false
      var at = Option.empty[Int]
      var count = 0

      original.linesIterator.foreach: line =>
         line match
            case header(_, table) =>
               inConfig = table.trim == "config"
               if inConfig && at.isEmpty then at = Some(count)
            case _ =>
               ()

         if !inConfig then
            kept += line
            count += 1

      val lines = kept.result()
      val rendered = Option.when(config.sections.nonEmpty)(config.render).toList
      val (before, after) = lines.splitAt(at.getOrElse(lines.size))
      val trimmed = before.reverse.dropWhile(_.isBlank).reverse
      val gap = if trimmed.isEmpty then Nil else List("")
      val rest = after.dropWhile(_.isBlank)

      (trimmed ++ gap ++ rendered ++ (if rest.isEmpty || rendered.isEmpty then Nil else List("")) ++ rest).mkString("", "\n", "\n")

   private[config] def key(name: String): String =
      if name.nonEmpty && name.forall(char => char.isLetterOrDigit && char < 128 || char == '_' || char == '-') then name else quote(name)

   private[config] def quote(text: String): String =
      val escaped = text.flatMap:
         case '"'                 => "\\\""
         case '\\'                => "\\\\"
         case '\n'                => "\\n"
         case '\t'                => "\\t"
         case char if char < ' '  => f"\\u${char.toInt}%04x"
         case char                => char.toString

      s"\"$escaped\""

   private[config] def literal(value: ConfigValue): String = value match
      case ConfigValue.Text(text)      => quote(text)
      case ConfigValue.Bool(flag)      => flag.toString
      case ConfigValue.Integer(number) => number.toString
      case ConfigValue.Real(number)    => if number.isWhole && number.abs < 1e15 then f"$number%.1f" else number.toString
      case ConfigValue.Texts(values)   => values.map(quote).mkString("[", ", ", "]")

   def parse(text: String): Either[String, (XideConfig, List[String])] =
      try
         table(fromJava(Toml().read(text).toMap)).flatMap(_.get("config")) match
            case None => Right((empty, Nil))

            case Some(config) =>
               table(config) match
                  case Some(sections) => Right(sectionsOf(sections))
                  case None           => Left("`config` must be a table")
      catch
         case NonFatal(e) => Left(e.getMessage)

   private type Table = Map[String, Any]

   private def sectionsOf(config: Table): (XideConfig, List[String]) =
      val problems = List.newBuilder[String]

      val sections = config.flatMap: (section, records) =>
         table(records).map: records =>
            unquote(section) -> records.flatMap: (record, field) =>
               val name = s"${unquote(section)}.${unquote(record)}"

               table(field).toRight("must be a table with `description` and `value`").flatMap(toField) match
                  case Right(value) =>
                     Some(unquote(record) -> value)
                  case Left(problem) =>
                     problems += s"Config `$name`: $problem"
                     None

      (XideConfig(sections), problems.result())

   private def toField(field: Table): Either[String, ConfigField] =
      val description = field.get("description").collect { case text: String => text }.getOrElse("")

      field.get("value") match
         case Some(text: String)   => Right(ConfigField(description, ConfigValue.Text(text)))
         case Some(flag: Boolean)  => Right(ConfigField(description, ConfigValue.Bool(flag)))
         case Some(number: Long)   => Right(ConfigField(description, ConfigValue.Integer(number)))
         case Some(number: Double) => Right(ConfigField(description, ConfigValue.Real(number)))

         case Some(values: List[?]) if values.forall(_.isInstanceOf[String]) =>
            Right(ConfigField(description, ConfigValue.Texts(values.map(_.toString))))

         case Some(other) => Left(s"unsupported value `$other`")
         case None        => Left("no `value`")

   private def table(value: Any): Option[Table] = value match
      case map: Map[?, ?] => Some(map.asInstanceOf[Table])
      case _              => None

   private def fromJava(value: Any): Any = value match
      case map: java.util.Map[?, ?] =>
         map.asInstanceOf[java.util.Map[Any, Any]].asScala.toMap.map((key, value) => key.toString -> fromJava(value))

      case list: java.util.List[?] =>
         list.asScala.toList.map(fromJava)

      case other =>
         other

   private def unquote(key: String): String =
      key.stripPrefix("\"").stripSuffix("\"")
