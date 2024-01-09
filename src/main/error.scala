sealed trait Error
case class BadChar(c: Char) extends Error
case object MissingExpr extends Error
case object UnparsedInput extends Error
case class Unexpected(bad: Option[Token], name: String) extends Error
