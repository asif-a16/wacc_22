package test.wacc.unit.codegen

import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import test.wacc.util.CustomMatchers._

import wacc.frontend.ast.Expr
import wacc.backend.codegen._
import wacc.backend.Instr._
import wacc.backend.GenericReg._
import wacc.backend.Operand._
import wacc.backend.CodegenCtx

/** Test suite for code generation of binary operations.
  */
class ExprBinaryOpCodegenTests extends AnyFlatSpec with Matchers {

  /** Test that the Add operation generates correct code for two integers.
    */
  "Add operation" should "generate correct code for two integers" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(
      Expr.Add(Expr.IntLiteral(5): Expr.Expr, Expr.IntLiteral(3): Expr.Expr),
      (Map.empty, Map.empty)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(1), Imm(3)),
        Mov(Generic(0), Imm(5)),
        Add(Generic(0), Generic(1))
      )
    )
  }

  /** Test that the Sub operation generates correct code for two integers.
    */
  "Sub operation" should "generate correct code for two integers" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(
      Expr.Sub(Expr.IntLiteral(5): Expr.Expr, Expr.IntLiteral(3): Expr.Expr),
      (Map.empty, Map.empty)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(1), Imm(3)),
        Mov(Generic(0), Imm(5)),
        Sub(Generic(0), Generic(1))
      )
    )
  }

  /** Test that the Mul operation generates correct code for two integers.
    */
  "Mul operation" should "generate correct code for two integers" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(
      Expr.Mul(Expr.IntLiteral(5): Expr.Expr, Expr.IntLiteral(3): Expr.Expr),
      (Map.empty, Map.empty)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(3)),
        Mov(Generic(1), Imm(5)),
        IMul(Generic(0), Some(Generic(1)))
      )
    )
  }

  /** Test that the Div operation generates correct code for two integers.
    */
  "Div operation" should "generate correct code for two integers" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(
      Expr.Div(Expr.IntLiteral(6): Expr.Expr, Expr.IntLiteral(3): Expr.Expr),
      (Map.empty, Map.empty)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(6)),
        Mov(Generic(1), Imm(3)),
        Push(Return()),
        Push(Remainder()),
        Mov(Return(), Generic(0)),
        Conv(Generic(0)),
        IDiv(Generic(1), Generic(0)),
        Mov(Generic(0), Return()),
        Pop(Remainder()),
        Pop(Return())
      )
    )
  }

  /** Test that the Mod operation generates correct code for two integers.
    */
  "Mod operation" should "generate correct code for two integers" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(
      Expr.Mod(Expr.IntLiteral(6): Expr.Expr, Expr.IntLiteral(4): Expr.Expr),
      (Map.empty, Map.empty)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(6)),
        Mov(Generic(1), Imm(4)),
        Push(Return()),
        Push(Remainder()),
        Mov(Return(), Generic(0)),
        Conv(Generic(0)),
        IDiv(Generic(1), Generic(0)),
        Mov(Generic(0), Remainder()),
        Pop(Remainder()),
        Pop(Return())
      )
    )
  }

  /** Test that the Greater operation generates correct code for two integers.
    */
  "Greater operation" should "generate correct code for two integers" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(
      Expr
        .Greater(Expr.IntLiteral(5): Expr.Expr, Expr.IntLiteral(3): Expr.Expr),
      (Map.empty, Map.empty)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(1), Imm(5), None),
        Mov(Generic(2), Imm(3), None),
        Cmp(Generic(1), Generic(2)),
        Jg(Label(".L1")),
        Mov(Generic(0), Imm(0), None),
        Jmp(Label(".L0")),
        Label(".L1"),
        Mov(Generic(0), Imm(1), None),
        Label(".L0")
      )
    )
  }

  /** Test that the GreaterEq operation generates correct code for two integers.
    */
  "GreaterEq operation" should "generate correct code for two integers" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(
      Expr.GreaterEq(
        Expr.IntLiteral(5): Expr.Expr,
        Expr.IntLiteral(3): Expr.Expr
      ),
      (Map.empty, Map.empty)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(1), Imm(5), None),
        Mov(Generic(2), Imm(3), None),
        Cmp(Generic(1), Generic(2)),
        Jg(Label(".L1")),
        Je(Label(".L1")),
        Mov(Generic(0), Imm(0), None),
        Jmp(Label(".L0")),
        Label(".L1"),
        Mov(Generic(0), Imm(1), None),
        Label(".L0")
      )
    )
  }

  /** Test that the Less operation generates correct code for two integers.
    */
  "Less operation" should "generate correct code for two integers" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(
      Expr.Less(Expr.IntLiteral(3): Expr.Expr, Expr.IntLiteral(5): Expr.Expr),
      (Map.empty, Map.empty)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(1), Imm(3), None),
        Mov(Generic(2), Imm(5), None),
        Cmp(Generic(1), Generic(2)),
        Jl(Label(".L1")),
        Mov(Generic(0), Imm(0), None),
        Jmp(Label(".L0")),
        Label(".L1"),
        Mov(Generic(0), Imm(1), None),
        Label(".L0")
      )
    )
  }

  /** Test that the LessEq operation generates correct code for two integers.
    */
  "LessEq operation" should "generate correct code for two integers" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(
      Expr.LessEq(Expr.IntLiteral(3): Expr.Expr, Expr.IntLiteral(5): Expr.Expr),
      (Map.empty, Map.empty)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(1), Imm(3), None),
        Mov(Generic(2), Imm(5), None),
        Cmp(Generic(1), Generic(2)),
        Jl(Label(".L1")),
        Je(Label(".L1")),
        Mov(Generic(0), Imm(0), None),
        Jmp(Label(".L0")),
        Label(".L1"),
        Mov(Generic(0), Imm(1), None),
        Label(".L0")
      )
    )
  }

  /** Test that the Eq operation generates correct code for two integers.
    */
  "Eq operation" should "generate correct code for two integers" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(
      Expr.Eq(Expr.IntLiteral(5): Expr.Expr, Expr.IntLiteral(5): Expr.Expr),
      (Map.empty, Map.empty)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(1), Imm(5), None),
        Mov(Generic(2), Imm(5), None),
        Cmp(Generic(1), Generic(2)),
        Je(Label(".L1")),
        Mov(Generic(0), Imm(0), None),
        Jmp(Label(".L0")),
        Label(".L1"),
        Mov(Generic(0), Imm(1), None),
        Label(".L0")
      )
    )
  }

  /** Test that the Neq operation generates correct code for two integers.
    */
  "Neq operation" should "generate correct code for two integers" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(
      Expr.Neq(Expr.IntLiteral(5): Expr.Expr, Expr.IntLiteral(3): Expr.Expr),
      (Map.empty, Map.empty)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(1), Imm(5), None),
        Mov(Generic(2), Imm(3), None),
        Cmp(Generic(1), Generic(2)),
        Jnz(Label(".L1")),
        Mov(Generic(0), Imm(0), None),
        Jmp(Label(".L0")),
        Label(".L1"),
        Mov(Generic(0), Imm(1), None),
        Label(".L0")
      )
    )
  }

  /** Test that the And operation generates correct code for two booleans.
    */
  "And operation" should "generate correct code for two booleans" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(
      Expr.And(
        Expr.BoolLiteral(true): Expr.Expr,
        Expr.BoolLiteral(false): Expr.Expr
      ),
      (Map.empty, Map.empty)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(0)),
        Mov(Generic(1), Imm(1)),
        Cmp(Generic(0), Imm(1)),
        Jne(Label(".L0")),
        Cmp(Generic(1), Imm(1)),
        Label(".L0"),
        Sete(Generic(0))
      )
    )
  }

  /** Test that the Or operation generates correct code for two booleans.
    */
  "Or operation" should "generate correct code for two booleans" in {
    given CodegenCtx()
    val (instrs, _) = codegenExpr(
      Expr.Or(
        Expr.BoolLiteral(true): Expr.Expr,
        Expr.BoolLiteral(false): Expr.Expr
      ),
      (Map.empty, Map.empty)
    )
    instrs should matchInstrSeq(
      List(
        Mov(Generic(0), Imm(0)),
        Mov(Generic(1), Imm(1)),
        Cmp(Generic(0), Imm(1)),
        Je(Label(".L0")),
        Cmp(Generic(1), Imm(1)),
        Label(".L0"),
        Sete(Generic(0))
      )
    )
  }
}
