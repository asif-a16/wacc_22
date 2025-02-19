package test.wacc.unit.codegen

import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import test.wacc.unit.codegen.CustomMatchers._

import wacc.frontend.ast.Expr
import wacc.backend.codegen._
import wacc.backend.Instr._
import wacc.backend.GenericReg.Generic
import wacc.backend.Operand.Imm

class ExprUnaryOpCodegenTests extends AnyFlatSpec with Matchers {

  "Not operation" should "generate correct code for true" in {
    val (instrs, reg) = codegenExpr(Expr.Not(Expr.BoolLiteral(true): Expr.Expr), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(1)), Not(Generic(0))))
    reg shouldEqual Generic(0)
  }

  it should "generate correct code for false" in {
    val (instrs, reg) = codegenExpr(Expr.Not(Expr.BoolLiteral(false): Expr.Expr), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(0)), Not(Generic(0))))
    reg shouldEqual Generic(0)
  }

  "Neg operation" should "generate correct code for positive integer" in {
    val (instrs, reg) = codegenExpr(Expr.Neg(Expr.IntLiteral(5): Expr.Expr), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(5)), Neg(Generic(0))))
    reg shouldEqual Generic(0)
  }

  it should "generate correct code for negative integer" in {
    val (instrs, reg) = codegenExpr(Expr.Neg(Expr.IntLiteral(-5): Expr.Expr), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(-5)), Neg(Generic(0))))
    reg shouldEqual Generic(0)
  }

  "Not operation" should "handle nested operations correctly" in {
    val (instrs, reg) = codegenExpr(Expr.Not(Expr.Not(Expr.BoolLiteral(true): Expr.Expr): Expr.Expr), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(1)), Not(Generic(0)), Not(Generic(0))))
    reg shouldEqual Generic(0)
  }

  "Neg operation" should "handle nested operations correctly" in {
    val (instrs, reg) = codegenExpr(Expr.Neg(Expr.Neg(Expr.IntLiteral(5): Expr.Expr): Expr.Expr), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(5)), Neg(Generic(0)), Neg(Generic(0))))
    reg shouldEqual Generic(0)
  }
}

