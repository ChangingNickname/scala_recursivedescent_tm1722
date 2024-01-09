import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers._

class part2 extends AnyFlatSpec {
    "expr" should "parse additions in a left-associative way" in {
        parser.parse("x + 5 + z") shouldBe Right(Prog(Nil, Add(Add(Var("x"), Val(5)), Var("z"))))
    }

    it should "parse right-associatively in the presence of parentheses" in {
        parser.parse("x + (5 + z)") shouldBe Right(Prog(Nil, Add(Var("x"), Add(Val(5), Var("z")))))
    }

    it should "work in assignments" in {
        parser.parse("x = 5 + 6; x + 2") shouldBe Right(Prog(List(Asgn("x", Add(Val(5), Val(6)))), Add(Var("x"), Val(2))))
    }

    it should "not allow for missing terms" in {
        parser.parse("+ 5") shouldBe a [Left[_, _]]
        parser.parse("x + y +") shouldBe a [Left[_, _]]
    }

    it should "not interleave with parentheses" in {
        parser.parse("(4 +) 5") shouldBe a [Left[_, _]]
    }

    "term" should "parse multiplications in a left-associative way" in {
        parser.parse("x * 5 * z") shouldBe Right(Prog(Nil, Mul(Mul(Var("x"), Val(5)), Var("z"))))
    }

    it should "parse right-associatively in the presence of parentheses" in {
        parser.parse("x * (5 * z)") shouldBe Right(Prog(Nil, Mul(Var("x"), Mul(Val(5), Var("z")))))
    }

    it should "work in assignments" in {
        parser.parse("x = 5 * 6; x * 2") shouldBe Right(Prog(List(Asgn("x", Mul(Val(5), Val(6)))), Mul(Var("x"), Val(2))))
    }

    it should "not allow for missing terms" in {
        parser.parse("* 5") shouldBe a [Left[_, _]]
        parser.parse("x * y *") shouldBe a [Left[_, _]]
    }

    it should "not interleave with parentheses" in {
        parser.parse("(4 *) 5") shouldBe a [Left[_, _]]
    }

    "prog" should "parse correct precedence for +/*" in {
        parser.parse("4 * y + 5 * x") shouldBe Right(Prog(Nil, Add(Mul(Val(4), Var("y")), Mul(Val(5), Var("x")))))
    }
    it should "allow parentheses to override" in {
        parser.parse("(4 + y) * (5 + x)") shouldBe Right(Prog(Nil, Mul(Add(Val(4), Var("y")), Add(Val(5), Var("x")))))
    }
}
