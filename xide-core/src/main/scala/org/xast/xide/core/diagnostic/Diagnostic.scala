package org.xast.xide.core.diagnostic

final case class Diagnostic(
   range: TextRange,
   severity: Severity,
   message: String,
)

final case class TextRange(start: TextPosition, end: TextPosition):

   def contains(position: TextPosition): Boolean =
      if start == end then position == start
      else !position.before(start) && position.before(end)

final case class TextPosition(line: Int, column: Int):

   def before(that: TextPosition): Boolean =
      line < that.line || line == that.line && column < that.column

enum Severity:
   case Error
   case Warning
   case Info
