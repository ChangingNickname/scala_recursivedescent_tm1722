import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers._

class part1 extends AnyFlatSpec {

    "prog" should "be able to parse no assignments" in {
        parser.parse("13") shouldBe Right(Prog(Nil, Val(13)))
        parser.parse("x") shouldBe Right(Prog(Nil, Var("x")))
    }

    it should "be able to parse assignments along with one expression" in {
        parser.parse("v = 34; y = v; y") shouldBe
            Right(Prog(List(Asgn("v", Val(34)), Asgn("y", Var("v"))), Var("y")))
    }

    it should "parse matching brackets" in {
        parser.parse("x = ((10)); ((((x))))") shouldBe
            Right(Prog(List(Asgn("x", Val(10))), Var("x")))
    }

    it should "reject missing terminal expression" in {
        parser.parse("v = 34;") shouldBe a [Left[_, _]]
    }

    it should "reject missing semicolons" in {
        // Unexpected(Some(Token.Nat(5)), "semicolon")
        // UnparsedInput
        parser.parse("v = 34 5") shouldBe a [Left[_, _]]
    }

    it should "reject mismatched brackets" in {
        parser.parse("x = 5); 2") shouldBe a [Left[_, _]]
        parser.parse("x = (5; 2") shouldBe a [Left[_, _]]
        parser.parse("x = 5; )") shouldBe a [Left[_, _]]
        parser.parse("x = 5; (") shouldBe a [Left[_, _]]
    }

    it should "reject parenthesised assignments" in {
        parser.parse("(x = 5); 2") shouldBe a [Left[_, _]]
    }
}
