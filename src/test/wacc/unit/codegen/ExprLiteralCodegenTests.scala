package test.wacc.unit.codegen

import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import test.wacc.unit.CustomMatchers._

import wacc.frontend.ast.Expr
import wacc.backend.codegen._
import wacc.backend.Instr.Mov
import wacc.backend.GenericReg.Generic
import wacc.backend.Operand.Imm
import wacc.backend.CodegenCtx

/** Test suite for code generation of expression literals.
  */
class ExprLiteralCodegenTests extends AnyFlatSpec with Matchers {

  /** Test that integer literals are generated correctly.
    */
  "integer literals" should "be generated correctly" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(Expr.IntLiteral(5), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(5))))
  }

  /** Test that integer literals handle zero correctly.
    */
  it should "handle zero correctly" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(Expr.IntLiteral(0), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(0))))
  }

  /** Test that integer literals handle negative numbers correctly.
    */
  it should "handle negative numbers correctly" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(Expr.IntLiteral(-10), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(-10))))
  }

  /** Test that multiple integer literals use different registers.
    */
  it should "use different registers for multiple" in {
    given CodegenCtx()
    val rids = LazyList.from(0)
    val (instrs1, _) = codegenExpr(Expr.IntLiteral(5), rids)
    val (instrs2, _) = codegenExpr(Expr.IntLiteral(10), rids.tail)
    instrs1 should matchInstrSeq(List(Mov(Generic(0), Imm(5))))
    instrs2 should matchInstrSeq(List(Mov(Generic(1), Imm(10))))
  }

  /** Test that char literals are generated correctly.
    */
  "char literals" should "be generated correctly" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(Expr.CharLiteral('a'), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm('a'.toInt))))
  }

  /** Test that char literals handle special characters correctly.
    */
  it should "handle special characters correctly" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(Expr.CharLiteral('\n'), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm('\n'.toInt))))
  }

  /** Test that multiple char literals use different registers.
    */
  it should "use different registers for multiple" in {
    given CodegenCtx()
    val rids = LazyList.from(0)
    val (instrs1, _) = codegenExpr(Expr.CharLiteral('a'), rids)
    val (instrs2, _) = codegenExpr(Expr.CharLiteral('b'), rids.tail)
    instrs1 should matchInstrSeq(List(Mov(Generic(0), Imm('a'.toInt))))
    instrs2 should matchInstrSeq(List(Mov(Generic(1), Imm('b'.toInt))))
  }

  /** Test that boolean literals handle true correctly.
    */
  "boolean literals" should "handle true correctly" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(Expr.BoolLiteral(true), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(1))))
  }

  /** Test that boolean literals handle false correctly.
    */
  it should "handle false correctly" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(Expr.BoolLiteral(false), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(0))))
  }

  /** Test that multiple boolean literals use different registers.
    */
  it should "use different registers for multiple" in {
    given CodegenCtx()
    val rids = LazyList.from(0)
    val (instrs1, _) = codegenExpr(Expr.BoolLiteral(true), rids)
    val (instrs2, _) = codegenExpr(Expr.BoolLiteral(false), rids.tail)
    instrs1 should matchInstrSeq(List(Mov(Generic(0), Imm(1))))
    instrs2 should matchInstrSeq(List(Mov(Generic(1), Imm(0))))
  }
}
