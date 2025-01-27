package wacc.frontend.unit.generator

import org.scalacheck.Gen
import wacc.frontend.syntax.Expr
import wacc.frontend.syntax.Expr.*

object ExprGen {

  // Base generators for atomic expressions
  val intLiteralGen: Gen[Expr] = Gen.choose(Int.MinValue, Int.MaxValue).map(IntLiteral.apply)
  val boolLiteralGen: Gen[Expr] = Gen.oneOf(true, false).map(BoolLiteral.apply)
  val charLiteralGen: Gen[Expr] = Gen.alphaChar.map(CharLiteral.apply)
  val strLiteralGen: Gen[Expr] = Gen.stringOfN(5, Gen.alphaChar).map(StrLiteral.apply)
  val identifierGen: Gen[Expr] = Gen.stringOfN(5, Gen.alphaChar).map(Identifier.apply)
  val pairLiteralGen: Gen[Expr] = Gen.const(PairLiteral)

  // Recursive generators for compound expressions
  def exprGen(depth: Int, width: Int): Gen[Expr] = {
    if (depth <= 0) Gen.oneOf(intLiteralGen, boolLiteralGen, charLiteralGen, strLiteralGen, identifierGen, pairLiteralGen)
    else {
      val subExpr = exprGen(depth - 1, width)
      Gen.oneOf(
        // Unary operators
        subExpr.map(Not.apply),
        subExpr.map(Neg.apply),
        subExpr.map(Len.apply),
        subExpr.map(Ord.apply),
        subExpr.map(Chr.apply),
        // Binary operators
        for {
          x <- subExpr
          y <- subExpr
        } yield Expr.Add(x, y),
        for {
          x <- subExpr
          y <- subExpr
        } yield Expr.Sub(x, y),
        for {
          x <- subExpr
          y <- subExpr
        } yield Expr.Mul(x, y),
        for {
          x <- subExpr
          y <- subExpr
        } yield Expr.Div(x, y),
        for {
          x <- subExpr
          y <- subExpr
        } yield Expr.And(x, y),
        // Array element
        for {
          ident <- Gen.stringOfN(5, Gen.alphaChar)
          es <- Gen.listOfN(width, subExpr)
        } yield Expr.ArrayElem(ident, es)
      )
    }
  }
}