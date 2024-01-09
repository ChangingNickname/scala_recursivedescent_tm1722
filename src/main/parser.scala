import scala.annotation.tailrec
import scala.collection.mutable

object parser {
    def parse(toks: List[Token]): Either[Error, Prog] = prog(toks) match {
        case (Nil, res) => res
        case _          => Left(UnparsedInput)
    }
    def parse(input: String): Either[Error, Prog] = lexer.lex(input).flatMap(parse)

    // exceptions are often used for control-flow within hand-written parsers
    // however this is not a nice way to be writing Scala code at all!
    // Instead, we'll use `Either[A, B]`. This is because other branches
    // may need to be attempted if one fails (error-directed control-flow).
    // In instances where this is not the case, a class that collects up a
    // list of errors mutably may be a better approach.
    private def prog(toks: List[Token]): (List[Token], Either[Error, Prog]) = ???

    //@tailrec
    private def asgns(toks: List[Token], decls: mutable.ListBuffer[Asgn]): (List[Token], Either[Error, List[Asgn]]) = ???

    private def asgn(toks: List[Token]): (List[Token], Either[Error, Asgn]) = ???

    private def expr(toks: List[Token]): (List[Token], Either[Error, Expr]) = term(toks)
    private def term(toks: List[Token]): (List[Token], Either[Error, Expr]) = atom(toks)

    private def atom(toks: List[Token]): (List[Token], Either[Error, Expr]) = ???
}
