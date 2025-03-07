package test.wacc.unit.codegen

import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import test.wacc.util.CustomMatchers._

import wacc.frontend.ast.Expr
import wacc.backend.codegen._
import wacc.backend.Instr._
import wacc.backend.GenericReg.Generic
import wacc.backend.Operand.Imm
import wacc.backend.CodegenCtx

/** Test suite for code generation of unary operations.
  */
class ExprUnaryOpCodegenTests extends AnyFlatSpec with Matchers {

  /** Test that the Not operation generates correct code for true.
    */
  "Not operation" should "generate correct code for true" in {
    given CodegenCtx()
    val (instrs, _) =
      codegenExpr(
        Expr.Not(Expr.BoolLiteral(true): Expr.Expr),
        (Map.empty, Map.empty)
      )
    instrs should matchInstrSeq(
      List(Mov(Generic(0), Imm(1), None), Xor(Generic(0), Imm(1)))
    )
  }

  /** Test that the Not operation generates correct code for false.
    */
  it should "generate correct code for false" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(
      Expr.Not(Expr.BoolLiteral(false): Expr.Expr),
      (Map.empty, Map.empty)
    )
    instrs should matchInstrSeq(
      List(Mov(Generic(0), Imm(0), None), Xor(Generic(0), Imm(1)))
    )
  }

  /** Test that the Not operation handles nested operations correctly.
    */
  it should "handle nested operations correctly" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(
      Expr.Not(Expr.Not(Expr.BoolLiteral(true): Expr.Expr): Expr.Expr),
      (Map.empty, Map.empty)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(1), None),
        Xor(Generic(0), Imm(1)),
        Xor(Generic(0), Imm(1))
      )
    )
  }

  /** Test that the Neg operation generates correct code for positive integer.
    */
  "Neg operation" should "generate correct code for positive integer" in {
    given CodegenCtx()
    val (instrs, _) =
      codegenExpr(
        Expr.Neg(Expr.IntLiteral(5): Expr.Expr),
        (Map.empty, Map.empty)
      )
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(5)), Neg(Generic(0))))
  }

  /** Test that the Neg operation generates correct code for negative integer.
    */
  it should "generate correct code for negative integer" in {
    given CodegenCtx()
    val (instrs, _) =
      codegenExpr(
        Expr.Neg(Expr.IntLiteral(-5): Expr.Expr),
        (Map.empty, Map.empty)
      )
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(-5)), Neg(Generic(0))))
  }

  /** Test that the Neg operation handles nested operations correctly.
    */
  it should "handle nested operations correctly" in pending //TODO: Fix this test
  /*{
    given CodegenCtx()
    val (instrs, _) = codegenExpr(
      Expr.Neg(Expr.Neg(Expr.IntLiteral(5): Expr.Expr): Expr.Expr),
      (Map.empty, Map.empty)
    )
    instrs should matchInstrSeq(
      List(Mov(Generic(0), Imm(5)), Neg(Generic(0)), Neg(Generic(0)))
    )
  }*/
}