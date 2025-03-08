package wacc.backend.optimisation
package test.wacc.unit.folding

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import wacc.error.{WaccError}
import wacc.frontend.ast.Expr._
import wacc.frontend.ast.Stmt._
import wacc.frontend.ast.{Expr, SymbolTable, Ident, SymbolTabled}
import wacc.frontend.ast.Type._
import wacc.frontend.ast.Symbol.{Variable, Function}
import wacc.backend.optimisation.Constants.{fold_stmt, stbled}

class ConstantFoldingSpec extends AnyFlatSpec with Matchers {

  val dummyPos = (0, 0)
  val emptyTable =
    new SymbolTable(Map[Ident, Variable](), Map[Ident, Function]())

  "fold_stmt" should "fold expressions in declarations" in {
    val ctx = new Constants.FoldCtx(List.newBuilder[WaccError], emptyTable)

    val intType: Type = TInt(dummyPos)
    val x: Ident = Ident("x")(dummyPos)

    val expr: Expr = Add(IntLiteral(5): Expr, IntLiteral(3): Expr)(dummyPos)
    val stmt = Declare(intType, x, expr)(dummyPos).stbled

    val result = fold_stmt(stmt)(using ctx)
    result match {
      case Declare(_, Ident("x"), IntLiteral(8)) => succeed
      case _ => fail(s"Expected folded declaration, got $result")
    }
  }

  it should "fold expressions in assignments" in {
    val ctx = new Constants.FoldCtx(List.newBuilder[WaccError], emptyTable)

    val lhs = Identifier(Ident("x")(dummyPos))(dummyPos)
    val rhs = Mul(IntLiteral(4): Expr, IntLiteral(3): Expr)(dummyPos)
    val stmt = Asgn(lhs, rhs)(dummyPos).stbled

    val result = Constants.fold_stmt(stmt)(using ctx)
    result match {
      case Asgn(Identifier(Ident("x")), IntLiteral(12)) => succeed
      case _ => fail(s"Expected folded assignment, got $result")
    }
  }

  it should "fold expressions in return statements" in {
    val ctx = new Constants.FoldCtx(List.newBuilder[WaccError], emptyTable)

    val expr =
      And(BoolLiteral(true)(dummyPos), BoolLiteral(false)(dummyPos))(dummyPos)
    val stmt = Return(expr)(dummyPos).stbled

    val result = Constants.fold_stmt(stmt)(using ctx)
    result match {
      case Return(BoolLiteral(false)) => succeed
      case _ => fail(s"Expected folded return statement, got $result")
    }
  }

  it should "fold expressions in if conditions" in {
    val ctx = new Constants.FoldCtx(List.newBuilder[WaccError], emptyTable)

    val cond =
      Or(BoolLiteral(true)(dummyPos), BoolLiteral(false)(dummyPos))(dummyPos)
    val thenBlock = SymbolTabled(List(), emptyTable)
    val elseBlock = SymbolTabled(List(), emptyTable)
    val stmt = If[SymbolTabled](cond, thenBlock, elseBlock)(dummyPos)

    val result = Constants.fold_stmt(stmt)(using ctx)
    result match {
      case If(BoolLiteral(true), _, _) => succeed
      case _ => fail(s"Expected folded if condition, got $result")
    }
  }

  it should "fold expressions in while conditions" in {
    val ctx = new Constants.FoldCtx(List.newBuilder[WaccError], emptyTable)

    val cond: EqualityBinOp =
      Eq(IntLiteral(5)(dummyPos), IntLiteral(5)(dummyPos))(dummyPos)
        .asInstanceOf[EqualityBinOp]
    cond.t = Some(TInt(dummyPos))
    val body = SymbolTabled(List(), emptyTable)
    val stmt = While[SymbolTabled](cond, body)(dummyPos)

    val result = Constants.fold_stmt(stmt)(using ctx)
    result match {
      case While(BoolLiteral(true), _) => succeed
      case _ => fail(s"Expected folded while condition, got $result")
    }
  }

  it should "fold nested expressions in print statements" in {
    val ctx = new Constants.FoldCtx(List.newBuilder[WaccError], emptyTable)

    val expr = Add(
      IntLiteral(1)(dummyPos),
      Mul(IntLiteral(2)(dummyPos), IntLiteral(3)(dummyPos))(dummyPos)
    )(dummyPos)
    val stmt = Print(expr)(dummyPos).stbled

    val result = Constants.fold_stmt(stmt)(using ctx)
    result match {
      case Print(IntLiteral(7)) => succeed
      case _ => fail(s"Expected folded print statement, got $result")
    }
  }

  it should "fold complex boolean expressions" in {
    val ctx = new Constants.FoldCtx(List.newBuilder[WaccError], emptyTable)

    val expr = And(
      Or(BoolLiteral(false)(dummyPos), BoolLiteral(true)(dummyPos))(dummyPos),
      Not(BoolLiteral(false)(dummyPos))(dummyPos)
    )(dummyPos)
    val stmt = Println(expr)(dummyPos).stbled

    val result = Constants.fold_stmt(stmt)(using ctx)
    result match {
      case Println(BoolLiteral(true)) => succeed
      case _ => fail(s"Expected folded println statement, got $result")
    }
  }
}
