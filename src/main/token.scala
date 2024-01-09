sealed trait Token
object Token {
    case object Eq extends Token
    case object Plus extends Token
    case object Times extends Token
    case object LParen extends Token
    case object RParen extends Token
    case object Semi extends Token
    case class Nat(x: BigInt) extends Token
    case class Ident(v: String) extends Token
}
