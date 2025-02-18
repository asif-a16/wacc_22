package wacc.backend

import wacc.frontend.ast.AST
import wacc.frontend.ast.Stmt._
import wacc.frontend.ast.Expr
import wacc.backend.Instr._
import wacc.backend.Directive._
import wacc.backend.Operand._
import wacc.backend.RealReg._
import wacc.frontend.ast.SymbolTabled
import scala.annotation.tailrec

object codegen {

    val preamable: Seq[Instr[RealReg]] = Seq(
        IntelSyntax("noprefix"),
        Global("main"),
        Section(".rodata"),
        // String pool goes here
        Text(),
        Label("main"),
    )

    val epilogue: Seq[Instr[RealReg]] = Seq(
        // printi
        Section(".rodata"),
        IntDir(2),
        Label(".L._printi_str0"),
        Asciz("%d"),
        Text(),
        Label("_printi"),
        Push(RBP),
        Mov(RBP, RSP),
        And(RSP, Imm(-16)),
        Mov(ESI, EDI),
        Lea(RDI, MemoryBase(RIP, Label(".L._printi_str0"))),
        Mov(AL, Imm(0)),
        Call("printf@plt"),
        Mov(RDI, Imm(0)),
        Call("fflush@plt"),
        Mov(RSP, RBP),
        Pop(RBP),
        Ret(),

        // prints
        Section(".rodata"),
        IntDir(4),
        Label(".L._prints_str0"),
        Asciz("%.*s"),
        Text(),
        Label("_prints"),
        Push(RBP),
        Mov(RBP, RSP),
        And(RSP, Imm(-16)),
        Mov(RDX, RDI),
        Mov(ESI, MType("dword ptr", MemoryBase(RDI, Imm(-4)))),
        Lea(RDI, MemoryBase(RIP, Label(".L._prints_str0"))),
        Mov(AL, Imm(0)),
        Call("printf@plt"),
        Mov(RDI, Imm(0)),
        Call("fflush@plt"),
        Mov(RSP, RBP),
        Pop(RBP),
        Ret(),

        // readi
        Section(".rodata"),
        IntDir(2),
        Label(".L._readi_str0"),
        Asciz("%d"),
        Text(),
        Label("_readi"),
        Push(RBP),
        Mov(RBP, RSP),
        And(RSP, Imm(-16)),
        Sub(RSP, Imm(16)),
        Mov(MType("dword ptr", MemoryBase(RSP)), EDI),
        Lea(RSI, MType("qword ptr", MemoryBase(RSP))),
        Lea(RDI, MemoryBase(RIP, Label(".L._readi_str0"))),
        Mov(AL, Imm(0)),
        Call("scanf@plt"),
        Mov(EAX, MType("dword ptr", MemoryBase(RSP))),
        Add(RSP, Imm(16)),
        Mov(RSP, RBP),
        Pop(RBP),
        Ret(),

        // errOverflow
        Section(".rodata"),
        IntDir(52),
        Label(".L._errOverflow_str0"),
        Asciz("fatal error: integer overflow or underflow occured\\n"),
        Text(),
        Label("_errOverflow"),
        And(RSP, Imm(-16)),
        Lea(RDI, MemoryBase(RIP, Label(".L._errOverflow_str0"))),
        Call(Label("_prints")),
        Mov(DIL, Imm(-1)),
        Call("exit@plt"),
    )

    def codegen(ast: AST): Seq[Instr[RealReg]] = preamable //++ codegenProgram(ast) //++ epilogue

    private def codegenProgram(ast: AST): Seq[Instr[GenericReg]] = {
        val curId = 0
        ???
    }

    @tailrec
    private def codegenStmts(stmts: Seq[Stmt[SymbolTabled]], rid: Int): (Seq[Instr[GenericReg]], Int) = stmts match {
        case Skip :: stmts => codegenStmts(stmts, rid)
        // case (x : )

        case Nil => (Nil, rid)
    }

    private def codegenExpr(expr: Expr.Expr, rid: Int): (Seq[Instr[GenericReg]], Operand[GenericReg], Int) = expr match {
        case Expr.IntLiteral(i) => (Nil, Imm(i), rid)
        case Expr.BoolLiteral(b) => (Nil, Imm(if (b) 1 else 0), rid)
        case Expr.CharLiteral(c) => (Nil, Imm(c.toInt), rid)
        // TODO: StringLiteral
        // case Expr.StringLiteral(s) => (Nil, Label(s), rid)

        case Expr.Not(e) =>
            val (instrs, op, rid1) = codegenExpr(e, rid)
            op match {
                case r: GenericReg => (instrs :+ Not(r), r, rid1)
                // Here, we assume that the immediate value inside here can only be a boolean
                case Imm(v) => (instrs, Imm(if (v == 0) 1 else 0), rid1)
                case _ => ??? // TODO: Error Well
            }

        case Expr.Neg(e) =>
            val (instrs, op, rid1) = codegenExpr(e, rid)
            op match {
                case r: GenericReg => (instrs :+ Neg(r), r, rid1)
                case Imm(v) => (instrs, Imm(-v), rid1)
                case _ => ??? // TODO: Error Well
            }

        // TODO: Len
        case Expr.Len(e) => ???

        // TODO: Ord
        case Expr.Ord(e) => ???

        // TODO: Chr
        case Expr.Chr(e) => ???

        case Expr.Add(e1, e2) =>
            val (instrs1, op1, rid1) = codegenExpr(e1, rid)
            val (instrs2, op2, rid2) = codegenExpr(e2, rid1)
            op1 match {
                case r1: GenericReg =>
                    (instrs1 ++ instrs2 :+ Add(r1, op2), r1, rid2)
                case Imm(v1) =>
                    // TODO: Assign a new register
                    ???
            }
    }
}