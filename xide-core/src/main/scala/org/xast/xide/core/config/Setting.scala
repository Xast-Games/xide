package org.xast.xide.core.config

final case class Setting[A](
   section: String,
   key: String,
   title: String,
   description: String,
   default: A,
   kind: SettingKind[A],
   restart: Boolean = false,
):

   def read(config: XideConfig): A =
      stored(config).getOrElse(default)

   def stored(config: XideConfig): Option[A] =
      config.field(section, key).flatMap(field => kind.read(field.value))

   def field(value: A): ConfigField =
      ConfigField(description, kind.write(value))

   def isDefault(config: XideConfig): Boolean =
      read(config) == default

final case class SettingsGroup(title: String, settings: List[Setting[?]])

sealed trait SettingKind[A]:
   def read(value: ConfigValue): Option[A]
   def write(value: A): ConfigValue

object SettingKind:

   case object Flag extends SettingKind[Boolean]:
      def read(value: ConfigValue): Option[Boolean] = value match
         case ConfigValue.Bool(flag) => Some(flag)
         case _                      => None

      def write(value: Boolean): ConfigValue = ConfigValue.Bool(value)

   case object Text extends SettingKind[String]:
      def read(value: ConfigValue): Option[String] = value match
         case ConfigValue.Text(text) => Some(text)
         case _                      => None

      def write(value: String): ConfigValue = ConfigValue.Text(value)

   final case class Choice(options: List[String]) extends SettingKind[String]:
      def read(value: ConfigValue): Option[String] = value match
         case ConfigValue.Text(text) => options.find(_.equalsIgnoreCase(text.trim))
         case _                      => None

      def write(value: String): ConfigValue = ConfigValue.Text(value)

   final case class Number(min: Long, max: Long) extends SettingKind[Long]:
      def read(value: ConfigValue): Option[Long] = value match
         case ConfigValue.Integer(number) => Some(number.max(min).min(max))
         case _                           => None

      def write(value: Long): ConfigValue = ConfigValue.Integer(value.max(min).min(max))

   case object Texts extends SettingKind[List[String]]:
      def read(value: ConfigValue): Option[List[String]] = value match
         case ConfigValue.Texts(values) => Some(values)
         case _                         => None

      def write(value: List[String]): ConfigValue = ConfigValue.Texts(value)
