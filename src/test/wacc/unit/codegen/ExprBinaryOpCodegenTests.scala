package test.wacc.unit.codegen

import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import test.wacc.unit.codegen.CustomMatchers._

import wacc.frontend.ast.Expr
import wacc.backend.codegen._
import wacc.backend.Instr._
import wacc.backend.GenericReg._
import wacc.backend.Operand._

class ExprBinaryOpCodegenTests extends AnyFlatSpec with Matchers {

  "Add operation" should "generate correct code for two integers" in {
    val (instrs, reg) = codegenExpr(
      Expr.Add(Expr.IntLiteral(5): Expr.Expr, Expr.IntLiteral(3): Expr.Expr),
      LazyList.from(0)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(3)),
        Mov(Generic(1), Imm(5)),
        Add(Generic(0), Generic(1))
      )
    )
  }

  "Sub operation" should "generate correct code for two integers" in {
    val (instrs, reg) = codegenExpr(
      Expr.Sub(Expr.IntLiteral(5): Expr.Expr, Expr.IntLiteral(3): Expr.Expr),
      LazyList.from(0)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(3)),
        Mov(Generic(1), Imm(5)),
        Sub(Generic(0), Generic(1))
      )
    )
  }

  "Mul operation" should "generate correct code for two integers" in {
    val (instrs, reg) = codegenExpr(
      Expr.Mul(Expr.IntLiteral(5): Expr.Expr, Expr.IntLiteral(3): Expr.Expr),
      LazyList.from(0)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(3)),
        Mov(Generic(1), Imm(5)),
        IMul(Generic(0), Some(Generic(1)))
      )
    )
  }

  "Div operation" should "generate correct code for two integers" in {
    val (instrs, reg) = codegenExpr(
      Expr.Div(Expr.IntLiteral(6): Expr.Expr, Expr.IntLiteral(3): Expr.Expr),
      LazyList.from(0)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(6)),
        Mov(Generic(1), Imm(3)),
        Push(Return),
        Push(Remainder),
        Mov(Return, Generic(0)),
        Mov(Remainder, MemoryBase(Generic(0), Imm(4))),
        Div(Generic(1)),
        Mov(Generic(0), Return),
        Pop(Remainder),
        Pop(Return)
      )
    )
  }

  "Mod operation" should "generate correct code for two integers" in {
    val (instrs, reg) = codegenExpr(
      Expr.Mod(Expr.IntLiteral(6): Expr.Expr, Expr.IntLiteral(4): Expr.Expr),
      LazyList.from(0)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(6)),
        Mov(Generic(1), Imm(4)),
        Push(Return),
        Push(Remainder),
        Mov(Return, Generic(0)),
        Mov(Remainder, MemoryBase(Generic(0), Imm(4))),
        Div(Generic(1)),
        Mov(Generic(0), Remainder),
        Pop(Remainder),
        Pop(Return)
      )
    )
  }

  "Greater operation" should "generate correct code for two integers" in {
    val (instrs, reg) = codegenExpr(
      Expr
        .Greater(Expr.IntLiteral(5): Expr.Expr, Expr.IntLiteral(3): Expr.Expr),
      LazyList.from(0)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(3)),
        Mov(Generic(1), Imm(5)),
        Cmp(Generic(0), Generic(1)),
        Jg(Label(".L0")),
        Mov(Generic(0), Imm(0)),
        Jmp(Label(".L1")),
        Label(".L0"),
        Mov(Generic(0), Imm(1)),
        Label(".L1")
      )
    )
  }

  "GreaterEq operation" should "generate correct code for two integers" in {
    val (instrs, reg) = codegenExpr(
      Expr.GreaterEq(
        Expr.IntLiteral(5): Expr.Expr,
        Expr.IntLiteral(3): Expr.Expr
      ),
      LazyList.from(0)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(3)),
        Mov(Generic(1), Imm(5)),
        Cmp(Generic(0), Generic(1)),
        Jg(Label(".L0")),
        Jz(Label(".L0")),
        Mov(Generic(0), Imm(0)),
        Jmp(Label(".L1")),
        Label(".L0"),
        Mov(Generic(0), Imm(1)),
        Label(".L1")
      )
    )
  }

  "Less operation" should "generate correct code for two integers" in {
    val (instrs, reg) = codegenExpr(
      Expr.Less(Expr.IntLiteral(3): Expr.Expr, Expr.IntLiteral(5): Expr.Expr),
      LazyList.from(0)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(5)),
        Mov(Generic(1), Imm(3)),
        Cmp(Generic(0), Generic(1)),
        Jl(Label(".L0")),
        Mov(Generic(0), Imm(0)),
        Jmp(Label(".L1")),
        Label(".L0"),
        Mov(Generic(0), Imm(1)),
        Label(".L1")
      )
    )
  }

  "LessEq operation" should "generate correct code for two integers" in {
    val (instrs, reg) = codegenExpr(
      Expr.LessEq(Expr.IntLiteral(3): Expr.Expr, Expr.IntLiteral(5): Expr.Expr),
      LazyList.from(0)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(5)),
        Mov(Generic(1), Imm(3)),
        Cmp(Generic(0), Generic(1)),
        Jl(Label(".L0")),
        Jz(Label(".L0")),
        Mov(Generic(0), Imm(0)),
        Jmp(Label(".L1")),
        Label(".L0"),
        Mov(Generic(0), Imm(1)),
        Label(".L1")
      )
    )
  }

  "Eq operation" should "generate correct code for two integers" in {
    val (instrs, reg) = codegenExpr(
      Expr.Eq(Expr.IntLiteral(5): Expr.Expr, Expr.IntLiteral(5): Expr.Expr),
      LazyList.from(0)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(5)),
        Mov(Generic(1), Imm(5)),
        Cmp(Generic(0), Generic(1)),
        Jz(Label(".L0")),
        Mov(Generic(0), Imm(0)),
        Jmp(Label(".L1")),
        Label(".L0"),
        Mov(Generic(0), Imm(1)),
        Label(".L1")
      )
    )
  }

  "Neq operation" should "generate correct code for two integers" in {
    val (instrs, reg) = codegenExpr(
      Expr.Neq(Expr.IntLiteral(5): Expr.Expr, Expr.IntLiteral(3): Expr.Expr),
      LazyList.from(0)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(3)),
        Mov(Generic(1), Imm(5)),
        Cmp(Generic(0), Generic(1)),
        Jnz(Label(".L0")),
        Mov(Generic(0), Imm(0)),
        Jmp(Label(".L1")),
        Label(".L0"),
        Mov(Generic(0), Imm(1)),
        Label(".L1")
      )
    )
  }

  "And operation" should "generate correct code for two booleans" in {
    val (instrs, reg) = codegenExpr(
      Expr.And(
        Expr.BoolLiteral(true): Expr.Expr,
        Expr.BoolLiteral(false): Expr.Expr
      ),
      LazyList.from(0)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(0)),
        Mov(Generic(1), Imm(1)),
        And(Generic(0), Generic(1))
      )
    )
  }

  "Or operation" should "generate correct code for two booleans" in {
    val (instrs, reg) = codegenExpr(
      Expr.Or(
        Expr.BoolLiteral(true): Expr.Expr,
        Expr.BoolLiteral(false): Expr.Expr
      ),
      LazyList.from(0)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(0)),
        Mov(Generic(1), Imm(1)),
        Or(Generic(0), Generic(1))
      )
    )
  }
}
