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
