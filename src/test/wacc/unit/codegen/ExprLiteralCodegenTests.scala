package test.wacc.unit.codegen

import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import test.wacc.unit.codegen.CustomMatchers._

import wacc.frontend.ast.Expr
import wacc.backend.codegen._
import wacc.backend.Instr.Mov
import wacc.backend.GenericReg.Generic
import wacc.backend.Operand.Imm

class ExprLiteralCodegenTests extends AnyFlatSpec with Matchers {
  "integer literals" should "be generated correctly" in {
    val (instrs, reg) = codegenExpr(Expr.IntLiteral(5), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(5))))
    reg shouldEqual Generic(0)
  }

  "integer literals" should "handle zero correctly" in {
    val (instrs, reg) = codegenExpr(Expr.IntLiteral(0), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(0))))
    reg shouldEqual Generic(0)
  }

  "integer literals" should "handle negative numbers correctly" in {
    val (instrs, reg) = codegenExpr(Expr.IntLiteral(-10), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(-10))))
    reg shouldEqual Generic(0)
  }

  "char literals" should "be generated correctly" in {
    val (instrs, reg) = codegenExpr(Expr.CharLiteral('a'), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm('a'.toInt))))
    reg shouldEqual Generic(0)
  }

  "char literals" should "handle special characters correctly" in {
    val (instrs, reg) = codegenExpr(Expr.CharLiteral('\n'), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm('\n'.toInt))))
    reg shouldEqual Generic(0)
  }

  "boolean literals" should "handle true correctly" in {
    val (instrs, reg) = codegenExpr(Expr.BoolLiteral(true), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(1))))
    reg shouldEqual Generic(0)
  }

  "boolean literals" should "handle false correctly" in {
    val (instrs, reg) = codegenExpr(Expr.BoolLiteral(false), LazyList.from(0))
    instrs should matchInstrSeq(List(Mov(Generic(0), Imm(0))))
    reg shouldEqual Generic(0)
  }

  "multiple integer literals" should "use different registers" in {
    val rids = LazyList.from(0)
    val (instrs1, reg1) = codegenExpr(Expr.IntLiteral(5), rids)
    val (instrs2, reg2) = codegenExpr(Expr.IntLiteral(10), rids.tail)
    instrs1 should matchInstrSeq(List(Mov(Generic(0), Imm(5))))
    reg1 shouldEqual Generic(0)
    instrs2 should matchInstrSeq(List(Mov(Generic(1), Imm(10))))
    reg2 shouldEqual Generic(1)
  }

  "multiple char literals" should "use different registers" in {
    val rids = LazyList.from(0)
    val (instrs1, reg1) = codegenExpr(Expr.CharLiteral('a'), rids)
    val (instrs2, reg2) = codegenExpr(Expr.CharLiteral('b'), rids.tail)
    instrs1 should matchInstrSeq(List(Mov(Generic(0), Imm('a'.toInt))))
    reg1 shouldEqual Generic(0)
    instrs2 should matchInstrSeq(List(Mov(Generic(1), Imm('b'.toInt))))
    reg2 shouldEqual Generic(1)
  }

  "multiple boolean literals" should "use different registers" in {
    val rids = LazyList.from(0)
    val (instrs1, reg1) = codegenExpr(Expr.BoolLiteral(true), rids)
    val (instrs2, reg2) = codegenExpr(Expr.BoolLiteral(false), rids.tail)
    instrs1 should matchInstrSeq(List(Mov(Generic(0), Imm(1))))
    reg1 shouldEqual Generic(0)
    instrs2 should matchInstrSeq(List(Mov(Generic(1), Imm(0))))
    reg2 shouldEqual Generic(1)
  }
}
