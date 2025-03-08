package wacc.backend.optimisation
package test.wacc.unit.folding


import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import wacc.error.{WaccError}
import wacc.frontend.ast.Expr._
import wacc.frontend.ast.{Expr, SymbolTable, Ident}
import wacc.frontend.ast.Symbol.{Variable, Function}
import wacc.frontend.ast.Type.TInt

class FoldConstantsSpec extends AnyFlatSpec with Matchers {
  val tbl = new SymbolTable(Map[Ident, Variable](), Map[Ident, Function]())

  "Constants.fold" should "fold multiplication with two known values" in {
    val pos = (0, 0)
    val l = IntLiteral(4)(pos)
    val r = IntLiteral(5)(pos)
    val mul = Mul(l, r)(pos)

    val result = Constants.fold(mul)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[IntLiteral]
    result.asInstanceOf[IntLiteral].x should be(20)
  }

  it should "return the original expression when both operands are unknown" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = Identifier(Ident("y")(pos))(pos)
    val mul = Mul(l, r)(pos)

    val result = Constants.fold(mul)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(mul)
  }

  it should "replace multiplication by 0 with 0" in {
    val pos = (0, 0)
    val l = IntLiteral(0)(pos)
    val r = Identifier(Ident("x")(pos))(pos)
    val mul = Mul(l, r)(pos)

    val result = Constants.fold(mul)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[IntLiteral]
    result.asInstanceOf[IntLiteral].x should be(0)
  }

  it should "remove multiplication by 1" in {
    val pos = (0, 0)
    val l = IntLiteral(1)(pos)
    val r = Identifier(Ident("x")(pos))(pos)
    val mul = Mul(l, r)(pos)

    val result = Constants.fold(mul)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(r)
  }

  it should "handle multiplication by 0 regardless of order" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = IntLiteral(0)(pos)
    val mul = Mul(l, r)(pos)

    val result = Constants.fold(mul)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[IntLiteral]
    result.asInstanceOf[IntLiteral].x should be(0)
  }

  it should "handle multiplication by 1 regardless of order" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = IntLiteral(1)(pos)
    val mul = Mul(l, r)(pos)

    val result = Constants.fold(mul)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(l)
  }

  "Constants.fold for division" should "fold division with two known values" in {
    val pos = (0, 0)
    val l = IntLiteral(20)(pos)
    val r = IntLiteral(4)(pos)
    val div = Div(l, r)(pos)

    val result = Constants.fold(div)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[IntLiteral]
    result.asInstanceOf[IntLiteral].x should be(5)
  }

  it should "return the original expression when both operands are unknown" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = Identifier(Ident("y")(pos))(pos)
    val div = Div(l, r)(pos)

    val result = Constants.fold(div)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(div)
  }

  it should "replace division by 1 with the numerator" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = IntLiteral(1)(pos)
    val div = Div(l, r)(pos)

    val result = Constants.fold(div)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(l)
  }

  it should "return 0 when 0 is divided by a non-zero value" in {
    val pos = (0, 0)
    val l = IntLiteral(0)(pos)
    val r = Identifier(Ident("x")(pos))(pos)
    val div = Div(l, r)(pos)

    val result = Constants.fold(div)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[IntLiteral]
    result.asInstanceOf[IntLiteral].x should be(0)
  }

  it should "not fold division by 0" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = IntLiteral(0)(pos)
    val div = Div(l, r)(pos)

    val result = Constants.fold(div)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(div)
  }

  "Constants.fold for addition" should "fold addition with two known values" in {
    val pos = (0, 0)
    val l = IntLiteral(4)(pos)
    val r = IntLiteral(5)(pos)
    val add = Add(l, r)(pos)

    val result = Constants.fold(add)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[IntLiteral]
    result.asInstanceOf[IntLiteral].x should be(9)
  }

  it should "return the original expression when both operands are unknown" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = Identifier(Ident("y")(pos))(pos)
    val add = Add(l, r)(pos)

    val result = Constants.fold(add)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(add)
  }

  it should "remove addition of 0" in {
    val pos = (0, 0)
    val l = IntLiteral(0)(pos)
    val r = Identifier(Ident("x")(pos))(pos)
    val add = Add(l, r)(pos)

    val result = Constants.fold(add)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(r)
  }

  it should "handle addition of 0 regardless of order" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = IntLiteral(0)(pos)
    val add = Add(l, r)(pos)

    val result = Constants.fold(add)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(l)
  }

  it should "not optimize addition of non-zero constants" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = IntLiteral(5)(pos)
    val add = Add(l, r)(pos)

    val result = Constants.fold(add)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(add)
  }

  "Constants.fold for subtraction" should "fold subtraction with two known values" in {
    val pos = (0, 0)
    val l = IntLiteral(10)(pos)
    val r = IntLiteral(4)(pos)
    val sub = Sub(l, r)(pos)

    val result = Constants.fold(sub)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[IntLiteral]
    result.asInstanceOf[IntLiteral].x should be(6)
  }

  it should "return the original expression when both operands are unknown" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = Identifier(Ident("y")(pos))(pos)
    val sub = Sub(l, r)(pos)

    val result = Constants.fold(sub)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(sub)
  }

  it should "remove subtraction of 0" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = IntLiteral(0)(pos)
    val sub = Sub(l, r)(pos)

    val result = Constants.fold(sub)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(l)
  }

  it should "convert 0 - x to -x" in {
    val pos = (0, 0)
    val l = IntLiteral(0)(pos)
    val r = Identifier(Ident("x")(pos))(pos)
    val sub = Sub(l, r)(pos)

    val result = Constants.fold(sub)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[Neg]
    result.asInstanceOf[Neg].e should be(r)
  }

  it should "not optimize subtraction of non-zero constants" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = IntLiteral(5)(pos)
    val sub = Sub(l, r)(pos)

    val result = Constants.fold(sub)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(sub)
  }

  "Constants.fold for logical AND" should "fold AND with two known values" in {
    val pos = (0, 0)
    val l = BoolLiteral(true)(pos)
    val r = BoolLiteral(false)(pos)
    val and = And(l, r)(pos)

    val result = Constants.fold(and)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[BoolLiteral]
    result.asInstanceOf[BoolLiteral].b should be(false)
  }

  it should "return the original expression when both operands are unknown" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = Identifier(Ident("y")(pos))(pos)
    val and = And(l, r)(pos)

    val result = Constants.fold(and)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(and)
  }

  it should "simplify to the second expression when first is true" in {
    val pos = (0, 0)
    val l = BoolLiteral(true)(pos)
    val r = Identifier(Ident("x")(pos))(pos)
    val and = And(l, r)(pos)

    val result = Constants.fold(and)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(r)
  }

  it should "simplify to false when first expression is false" in {
    val pos = (0, 0)
    val l = BoolLiteral(false)(pos)
    val r = Identifier(Ident("x")(pos))(pos)
    val and = And(l, r)(pos)

    val result = Constants.fold(and)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[BoolLiteral]
    result.asInstanceOf[BoolLiteral].b should be(false)
  }

  it should "simplify to the first expression when second is true" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = BoolLiteral(true)(pos)
    val and = And(l, r)(pos)

    val result = Constants.fold(and)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(l)
  }

  it should "simplify to false when second expression is false" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = BoolLiteral(false)(pos)
    val and = And(l, r)(pos)

    val result = Constants.fold(and)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[BoolLiteral]
    result.asInstanceOf[BoolLiteral].b should be(false)
  }

  "Constants.fold for logical OR" should "fold OR with two known values" in {
    val pos = (0, 0)
    val l = BoolLiteral(true)(pos)
    val r = BoolLiteral(false)(pos)
    val or = Or(l, r)(pos)

    val result = Constants.fold(or)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[BoolLiteral]
    result.asInstanceOf[BoolLiteral].b should be(true)
  }

  it should "return the original expression when both operands are unknown" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = Identifier(Ident("y")(pos))(pos)
    val or = Or(l, r)(pos)

    val result = Constants.fold(or)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(or)
  }

  it should "simplify to true when first expression is true" in {
    val pos = (0, 0)
    val l = BoolLiteral(true)(pos)
    val r = Identifier(Ident("x")(pos))(pos)
    val or = Or(l, r)(pos)

    val result = Constants.fold(or)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[BoolLiteral]
    result.asInstanceOf[BoolLiteral].b should be(true)
  }

  it should "simplify to the second expression when first is false" in {
    val pos = (0, 0)
    val l = BoolLiteral(false)(pos)
    val r = Identifier(Ident("x")(pos))(pos)
    val or = Or(l, r)(pos)

    val result = Constants.fold(or)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(r)
  }

  it should "simplify to true when second expression is true" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = BoolLiteral(true)(pos)
    val or = Or(l, r)(pos)

    val result = Constants.fold(or)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[BoolLiteral]
    result.asInstanceOf[BoolLiteral].b should be(true)
  }

  it should "simplify to the first expression when second is false" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = BoolLiteral(false)(pos)
    val or = Or(l, r)(pos)

    val result = Constants.fold(or)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(l)
  }

  "Constants.fold for comparison operations" should "fold Greater with two known values" in {
    val pos = (0, 0)
    val l = IntLiteral(10)(pos)
    val r = IntLiteral(5)(pos)
    val greater = Greater(l, r)(pos)

    val result = Constants.fold(greater)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[BoolLiteral]
    result.asInstanceOf[BoolLiteral].b should be(true)
  }

  it should "fold Greater with two equal known values" in {
    val pos = (0, 0)
    val l = IntLiteral(5)(pos)
    val r = IntLiteral(5)(pos)
    val greater = Greater(l, r)(pos)

    val result = Constants.fold(greater)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[BoolLiteral]
    result.asInstanceOf[BoolLiteral].b should be(false)
  }

  it should "fold GreaterEq with two known values" in {
    val pos = (0, 0)
    val l = IntLiteral(5)(pos)
    val r = IntLiteral(5)(pos)
    val greaterEq = GreaterEq(l, r)(pos)

    val result = Constants.fold(greaterEq)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[BoolLiteral]
    result.asInstanceOf[BoolLiteral].b should be(true)
  }

  it should "fold Less with two known values" in {
    val pos = (0, 0)
    val l = IntLiteral(3)(pos)
    val r = IntLiteral(7)(pos)
    val less = Less(l, r)(pos)

    val result = Constants.fold(less)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[BoolLiteral]
    result.asInstanceOf[BoolLiteral].b should be(true)
  }

  it should "fold LessEq with two known values" in {
    val pos = (0, 0)
    val l = IntLiteral(7)(pos)
    val r = IntLiteral(7)(pos)
    val lessEq = LessEq(l, r)(pos)

    val result = Constants.fold(lessEq)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[BoolLiteral]
    result.asInstanceOf[BoolLiteral].b should be(true)
  }

  it should "handle comparison with unknown values" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = IntLiteral(5)(pos)
    val greater = Greater(l, r)(pos)

    val result = Constants.fold(greater)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(a[Greater])
    result.asInstanceOf[Greater].left should be(l)
    result.asInstanceOf[Greater].right should be(r)
  }

  it should "correctly denormalize negated comparison" in {
    val pos = (0, 0)
    val x = Identifier(Ident("x")(pos))(pos)
    val negx = Neg(x)(pos)
    val lessEq = LessEq(negx, IntLiteral(0)(pos))(pos)

    val result = Constants.fold(lessEq)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(a[GreaterEq])
    result.asInstanceOf[GreaterEq].left should be(x)
    result.asInstanceOf[GreaterEq].right should be(IntLiteral(0)(pos))
  }

  it should "correctly denormalize subtraction in comparison" in {
    val pos = (0, 0)
    val x = Identifier(Ident("x")(pos))(pos)
    val y = Identifier(Ident("y")(pos))(pos)
    val sub = Sub(x, y)(pos)
    val less = Less(sub, IntLiteral(0)(pos))(pos)

    val result = Constants.fold(less)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(a[Greater])
    result.asInstanceOf[Greater].left should be(y)
    result.asInstanceOf[Greater].right should be(x)
  }

  "Constants.fold for equality operations" should "fold Eq with two equal known values" in {
    val pos = (0, 0)
    val l = IntLiteral(5)(pos)
    val r = IntLiteral(5)(pos)
    val eq = Eq(l, r)(pos).asInstanceOf[EqualityBinOp]
    eq.t = Some(TInt())

    val result = Constants.fold(eq)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[BoolLiteral]
    result.asInstanceOf[BoolLiteral].b should be(true)
  }

  it should "fold Eq with two different known values" in {
    val pos = (0, 0)
    val l = IntLiteral(5)(pos)
    val r = IntLiteral(7)(pos)
    val eq = Eq(l, r)(pos).asInstanceOf[EqualityBinOp]
    eq.t = Some(TInt())

    val result = Constants.fold(eq)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[BoolLiteral]
    result.asInstanceOf[BoolLiteral].b should be(false)
  }

  it should "fold Neq with two equal known values" in {
    val pos = (0, 0)
    val l = IntLiteral(5)(pos)
    val r = IntLiteral(5)(pos)
    val neq = Neq(l, r)(pos).asInstanceOf[EqualityBinOp]
    neq.t = Some(TInt())

    val result = Constants.fold(neq)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[BoolLiteral]
    result.asInstanceOf[BoolLiteral].b should be(false)
  }

  it should "fold Neq with two different known values" in {
    val pos = (0, 0)
    val l = IntLiteral(5)(pos)
    val r = IntLiteral(7)(pos)
    val neq = Neq(l, r)(pos).asInstanceOf[EqualityBinOp]
    neq.t = Some(TInt())

    val result = Constants.fold(neq)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[BoolLiteral]
    result.asInstanceOf[BoolLiteral].b should be(true)
  }

  it should "handle equality with unknown values" in {
    val pos = (0, 0)
    val l = Identifier(Ident("x")(pos))(pos)
    val r = IntLiteral(5)(pos)
    val eq = Eq(l, r)(pos).asInstanceOf[EqualityBinOp]
    eq.t = Some(TInt())

    val result = Constants.fold(eq)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(a[Eq])
    result.asInstanceOf[Eq].left should be(l)
    result.asInstanceOf[Eq].right should be(r)
  }

  it should "correctly denormalize negated equality" in {
    val pos = (0, 0)
    val x = Identifier(Ident("x")(pos))(pos)
    val negx = Neg(x)(pos)
    val eq = Eq(negx, IntLiteral(0)(pos))(pos).asInstanceOf[EqualityBinOp]
    eq.t = Some(TInt())

    val result = Constants.fold(eq)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(a[Eq])
    result.asInstanceOf[Eq].left should be(x)
    result.asInstanceOf[Eq].right should be(IntLiteral(0)(pos))
  }

  it should "correctly denormalize subtraction in equality" in {
    val pos = (0, 0)
    val x = Identifier(Ident("x")(pos))(pos)
    val y = Identifier(Ident("y")(pos))(pos)
    val sub = Sub(x, y)(pos)
    val eq = Eq(sub, IntLiteral(0)(pos))(pos).asInstanceOf[EqualityBinOp]
    eq.t = Some(TInt())

    val result = Constants.fold(eq)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(a[Eq])
    result.asInstanceOf[Eq].left should be(x)
    result.asInstanceOf[Eq].right should be(y)
  }

  it should "correctly denormalize negated inequality" in {
    val pos = (0, 0)
    val x = Identifier(Ident("x")(pos))(pos)
    val negx = Neg(x)(pos)
    val neq = Neq(negx, IntLiteral(0)(pos))(pos).asInstanceOf[EqualityBinOp]
    neq.t = Some(TInt())

    val result = Constants.fold(neq)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(a[Neq])
    result.asInstanceOf[Neq].left should be(x)
    result.asInstanceOf[Neq].right should be(IntLiteral(0)(pos))
  }

  it should "correctly denormalize subtraction in inequality" in {
    val pos = (0, 0)
    val x = Identifier(Ident("x")(pos))(pos)
    val y = Identifier(Ident("y")(pos))(pos)
    val sub = Sub(x, y)(pos)
    val neq = Neq(sub, IntLiteral(0)(pos))(pos).asInstanceOf[EqualityBinOp]
    neq.t = Some(TInt())

    val result = Constants.fold(neq)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(a[Neq])
    result.asInstanceOf[Neq].left should be(x)
    result.asInstanceOf[Neq].right should be(y)
  }

  "Constants.fold for logical NOT" should "convert !(x == y) to (x != y)" in {
    val pos = (0, 0)
    val x = Identifier(Ident("x")(pos))(pos)
    val y = Identifier(Ident("y")(pos))(pos)
    val eq = Eq(x, y)(pos).asInstanceOf[EqualityBinOp]
    eq.t = Some(TInt())
    val not = Not(eq)(pos)

    val result = Constants.fold(not)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(a[Neq])
    result.asInstanceOf[Neq].left should be(x)
    result.asInstanceOf[Neq].right should be(y)
  }

  it should "convert !(x != y) to (x == y)" in {
    val pos = (0, 0)
    val x = Identifier(Ident("x")(pos))(pos)
    val y = Identifier(Ident("y")(pos))(pos)
    val neq = Neq(x, y)(pos).asInstanceOf[EqualityBinOp]
    neq.t = Some(TInt())
    val not = Not(neq)(pos)

    val result = Constants.fold(not)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(a[Eq])
    result.asInstanceOf[Eq].left should be(x)
    result.asInstanceOf[Eq].right should be(y)
  }

  it should "negate boolean literals" in {
    val pos = (0, 0)
    val trueLiteral = BoolLiteral(true)(pos)
    val falseLiteral = BoolLiteral(false)(pos)

    val notTrue = Not(trueLiteral)(pos)
    val notFalse = Not(falseLiteral)(pos)

    val resultNotTrue = Constants.fold(notTrue)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )
    val resultNotFalse = Constants.fold(notFalse)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    resultNotTrue shouldBe a[BoolLiteral]
    resultNotTrue.asInstanceOf[BoolLiteral].b should be(false)

    resultNotFalse shouldBe a[BoolLiteral]
    resultNotFalse.asInstanceOf[BoolLiteral].b should be(true)
  }

  it should "convert !(x && y) to !x || !y" in {
    val pos = (0, 0)
    val x = Identifier(Ident("x")(pos))(pos)
    val y = Identifier(Ident("y")(pos))(pos)
    val and = And(x, y)(pos)
    val not = Not(and)(pos)

    val result = Constants.fold(not)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(a[Or])
    val orResult = result.asInstanceOf[Or]
    orResult.left should be(a[Not])
    orResult.left.asInstanceOf[Not].e should be(x)
    orResult.right should be(a[Not])
    orResult.right.asInstanceOf[Not].e should be(y)
  }

  it should "convert !(x || y) to !x && !y" in {
    val pos = (0, 0)
    val x = Identifier(Ident("x")(pos))(pos)
    val y = Identifier(Ident("y")(pos))(pos)
    val or = Or(x, y)(pos)
    val not = Not(or)(pos)

    val result = Constants.fold(not)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(a[And])
    val andResult = result.asInstanceOf[And]
    andResult.left should be(a[Not])
    andResult.left.asInstanceOf[Not].e should be(x)
    andResult.right should be(a[Not])
    andResult.right.asInstanceOf[Not].e should be(y)
  }

  it should "also fold nested expressions inside converted expressions" in {
    val pos = (0, 0)
    val trueLiteral = BoolLiteral(true)(pos)
    val falseLiteral = BoolLiteral(false)(pos)
    val and = And(trueLiteral, falseLiteral)(pos)
    val not = Not(and)(pos)

    val result = Constants.fold(not)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(a[BoolLiteral])
    result.asInstanceOf[BoolLiteral].b should be(true)
  }

  it should "return the original expression for unsupported Not patterns" in {
    val pos = (0, 0)
    val x = Identifier(Ident("x")(pos))(pos)
    val not = Not(x)(pos)

    val result = Constants.fold(not)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(not)
  }

  "Constants.fold for negation" should "negate integer literals" in {
    val pos = (0, 0)
    val intLiteral = IntLiteral(5)(pos)
    val neg = Neg(intLiteral)(pos)

    val result = Constants.fold(neg)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[IntLiteral]
    result.asInstanceOf[IntLiteral].x should be(-5)
  }

  it should "convert double negation to the original value" in {
    val pos = (0, 0)
    val x = Identifier(Ident("x")(pos))(pos)
    val doubleNeg = Neg(Neg(x)(pos))(pos)

    val result = Constants.fold(doubleNeg)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(x)
  }

  it should "convert negation of addition to subtraction" in {
    val pos = (0, 0)
    val x = Identifier(Ident("x")(pos))(pos)
    val y = Identifier(Ident("y")(pos))(pos)
    val add = Add(x, y)(pos)
    val negAdd = Neg(add)(pos)

    val result = Constants.fold(negAdd)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(a[Sub])
    val subResult = result.asInstanceOf[Sub]
    subResult.left should be(a[Neg])
    subResult.left.asInstanceOf[Neg].e should be(x)
    subResult.right should be(y)
  }

  it should "convert negation of subtraction to reversed subtraction" in {
    val pos = (0, 0)
    val x = Identifier(Ident("x")(pos))(pos)
    val y = Identifier(Ident("y")(pos))(pos)
    val sub = Sub(x, y)(pos)
    val negSub = Neg(sub)(pos)

    val result = Constants.fold(negSub)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(a[Sub])
    val subResult = result.asInstanceOf[Sub]
    subResult.left should be(y)
    subResult.right should be(x)
  }

  it should "handle nested folding in converted expressions" in {
    val pos = (0, 0)
    val x = IntLiteral(5)(pos)
    val y = IntLiteral(3)(pos)
    val sub = Sub(x, y)(pos)
    val negSub = Neg(sub)(pos)

    val result = Constants.fold(negSub)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[IntLiteral]
    result.asInstanceOf[IntLiteral].x should be(-2)
  }

  it should "return negation for unsupported patterns" in {
    val pos = (0, 0)
    val x = Identifier(Ident("x")(pos))(pos)
    val neg = Neg(x)(pos)

    val result = Constants.fold(neg)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result should be(neg)
  }

  "Constants.fold for miscellaneous operations" should "fold nested expressions in Len" in {
    val pos = (0, 0)
    val innerExpr = Add(IntLiteral(1)(pos), IntLiteral(2)(pos))(pos)
    val arrayElem = ArrayElem(Ident("a")(pos), List(innerExpr))(pos)
    val len = Len(arrayElem)(pos)

    val result = Constants.fold(len)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[Len]
    val resultLen = result.asInstanceOf[Len]
    resultLen.e shouldBe a[ArrayElem]
    val resultArrayElem = resultLen.e.asInstanceOf[ArrayElem]
    resultArrayElem.es.head shouldBe a[IntLiteral]
    resultArrayElem.es.head.asInstanceOf[IntLiteral].x should be(3)
  }

  it should "fold nested expressions in Ord" in {
    val pos = (0, 0)
    val innerExpr = Add(IntLiteral(1)(pos), IntLiteral(2)(pos))(pos)
    val arrayElem = ArrayElem(Ident("a")(pos), List(innerExpr))(pos)
    val ord = Ord(arrayElem)(pos)

    val result = Constants.fold(ord)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[Ord]
    val resultOrd = result.asInstanceOf[Ord]
    resultOrd.e shouldBe a[ArrayElem]
    val resultArrayElem = resultOrd.e.asInstanceOf[ArrayElem]
    resultArrayElem.es.head shouldBe a[IntLiteral]
    resultArrayElem.es.head.asInstanceOf[IntLiteral].x should be(3)
  }

  it should "fold nested expressions in Chr" in {
    val pos = (0, 0)
    val innerExpr = Add(IntLiteral(65)(pos), IntLiteral(1)(pos))(pos)
    val chr = Chr(innerExpr)(pos)

    val result = Constants.fold(chr)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[Chr]
    val resultChr = result.asInstanceOf[Chr]
    resultChr.e shouldBe a[IntLiteral]
    resultChr.e.asInstanceOf[IntLiteral].x should be(66)
  }

  it should "fold expressions in array elements" in {
    val pos = (0, 0)
    val index1 = Add(IntLiteral(1)(pos), IntLiteral(2)(pos))(pos)
    val index2 = Sub(IntLiteral(10)(pos), IntLiteral(5)(pos))(pos)
    val arrayElem = ArrayElem(Ident("arr")(pos), List(index1, index2))(pos)

    val result = Constants.fold(arrayElem)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[ArrayElem]
    val resultArrayElem = result.asInstanceOf[ArrayElem]
    resultArrayElem.i.ident should be("arr")
    resultArrayElem.es.length should be(2)
    resultArrayElem.es(0) shouldBe a[IntLiteral]
    resultArrayElem.es(0).asInstanceOf[IntLiteral].x should be(3)
    resultArrayElem.es(1) shouldBe a[IntLiteral]
    resultArrayElem.es(1).asInstanceOf[IntLiteral].x should be(5)
  }

  it should "fold expressions in Fst" in {
    val pos = (0, 0)
    val innerExpr = Add(IntLiteral(1)(pos), IntLiteral(2)(pos))(pos)
    val arrayElem = ArrayElem(Ident("a")(pos), List(innerExpr))(pos)
    val fst = Fst(arrayElem)(pos)

    val result = Constants.fold(fst)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[Fst]
    val resultFst = result.asInstanceOf[Fst]
    resultFst.e shouldBe a[ArrayElem]
    val resultArrayElem = resultFst.e.asInstanceOf[ArrayElem]
    resultArrayElem.es.head shouldBe a[IntLiteral]
    resultArrayElem.es.head.asInstanceOf[IntLiteral].x should be(3)
  }

  it should "fold expressions in Snd" in {
    val pos = (0, 0)
    val innerExpr = Add(IntLiteral(1)(pos), IntLiteral(2)(pos))(pos)
    val arrayElem = ArrayElem(Ident("a")(pos), List(innerExpr))(pos)
    val snd = Snd(arrayElem)(pos)

    val result = Constants.fold(snd)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[Snd]
    val resultSnd = result.asInstanceOf[Snd]
    resultSnd.e shouldBe a[ArrayElem]
    val resultArrayElem = resultSnd.e.asInstanceOf[ArrayElem]
    resultArrayElem.es.head shouldBe a[IntLiteral]
    resultArrayElem.es.head.asInstanceOf[IntLiteral].x should be(3)
  }

  it should "fold expressions in array literals" in {
    val pos = (0, 0)
    val expr1 = Add(IntLiteral(1)(pos), IntLiteral(2)(pos))(pos)
    val expr2 = Sub(IntLiteral(10)(pos), IntLiteral(5)(pos))(pos)
    val expr3 = Mul(IntLiteral(3)(pos), IntLiteral(4)(pos))(pos)
    val arrayLiter = ArrayLiter(List(expr1, expr2, expr3))(pos)

    val result = Constants.fold(arrayLiter)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[ArrayLiter]
    val resultArrayLiter = result.asInstanceOf[ArrayLiter]
    resultArrayLiter.es.length should be(3)
    resultArrayLiter.es(0) shouldBe a[IntLiteral]
    resultArrayLiter.es(0).asInstanceOf[IntLiteral].x should be(3)
    resultArrayLiter.es(1) shouldBe a[IntLiteral]
    resultArrayLiter.es(1).asInstanceOf[IntLiteral].x should be(5)
    resultArrayLiter.es(2) shouldBe a[IntLiteral]
    resultArrayLiter.es(2).asInstanceOf[IntLiteral].x should be(12)
  }

  it should "fold expressions in NewPair" in {
    val pos = (0, 0)
    val left = Add(IntLiteral(1)(pos), IntLiteral(2)(pos))(pos)
    val right = Sub(IntLiteral(10)(pos), IntLiteral(5)(pos))(pos)
    val newPair = NewPair(left, right)(pos)

    val result = Constants.fold(newPair)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[NewPair]
    val resultNewPair = result.asInstanceOf[NewPair]
    resultNewPair.fst shouldBe a[IntLiteral]
    resultNewPair.fst.asInstanceOf[IntLiteral].x should be(3)
    resultNewPair.snd shouldBe a[IntLiteral]
    resultNewPair.snd.asInstanceOf[IntLiteral].x should be(5)
  }

  it should "fold expressions in function call arguments" in {
    val pos = (0, 0)
    val arg1 = Add(IntLiteral(1)(pos), IntLiteral(2)(pos))(pos)
    val arg2 = Sub(IntLiteral(10)(pos), IntLiteral(5)(pos))(pos)
    val call = Call(Ident("func")(pos), List(arg1, arg2))(pos)

    val result = Constants.fold(call)(using
      Constants.FoldCtx(List.newBuilder[WaccError], tbl)
    )

    result shouldBe a[Call]
    val resultCall = result.asInstanceOf[Call]
    resultCall.ident.ident should be("func")
    resultCall.args.length should be(2)
    resultCall.args(0) shouldBe a[IntLiteral]
    resultCall.args(0).asInstanceOf[IntLiteral].x should be(3)
    resultCall.args(1) shouldBe a[IntLiteral]
    resultCall.args(1).asInstanceOf[IntLiteral].x should be(5)
  }
}
