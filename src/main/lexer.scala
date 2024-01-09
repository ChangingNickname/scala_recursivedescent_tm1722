import scala.annotation.{switch, tailrec}
import scala.collection.mutable

object lexer {
    def lex(input: String): Either[Error, List[Token]] = lex(input, off = 0, mutable.ListBuffer.empty)

    @tailrec
    private def lex(input: String, off: Int, toks: mutable.ListBuffer[Token]): Either[Error, List[Token]] = {
        input.lift(off) match {
            case None => Right(toks.toList)
            case Some(c) if c.isWhitespace => lex(input, off+1, toks)
            // annotations like @switch and @tailrec aren't required for Scala to
            // do optimisations, but it will make a compiler error if the optimisation
            // was not possible.
            case Some(c) => (c: @switch) match {
                case c@('0' | '1' | '2' | '3' | '4' | '5' | '6' | '7' | '8' | '9') =>
                    val (off2, n) = lexNat(input, off+1, n = c.asDigit)
                    lex(input, off2, toks += Token.Nat(n))
                case '+' => lex(input, off+1, toks += Token.Plus)
                case '*' => lex(input, off+1, toks += Token.Times)
                case '(' => lex(input, off+1, toks += Token.LParen)
                case ')' => lex(input, off+1, toks += Token.RParen)
                case '=' => lex(input, off+1, toks += Token.Eq)
                case ';' => lex(input, off+1, toks += Token.Semi)
                // ideally, this would roll out all 52 letters to generate a switch --
                // for optimisation's sake of course. Code style wise, this is much better.
                case c if c.isLetter =>
                    val (off2, tok) = lexIdent(input, off+1, start = off)
                    lex(input, off2, toks += Token.Ident(tok))
                case c => Left(BadChar(c))
            }
        }
    }

    @tailrec
    private def lexNat(input: String, off: Int, n: BigInt): (Int, BigInt) = input.lift(off) match {
        case Some(c) if c.isDigit => lexNat(input, off+1, n * 10 + c.asDigit)
        case _ => (off, n)
    }

    @tailrec
    private def lexIdent(input: String, off: Int, start: Int): (Int, String) = input.lift(off) match {
        case Some(c) if c.isLetterOrDigit => lexIdent(input, off+1, start)
        case _ => (off, input.substring(start, off))
    }
}
