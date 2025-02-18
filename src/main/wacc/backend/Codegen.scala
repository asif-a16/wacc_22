package wacc.backend

import wacc.frontend.ast.AST
import wacc.frontend.ast.Stmt._
import wacc.frontend.ast.Expr
import wacc.backend.Instr._
import wacc.backend.Directive._
import wacc.backend.Operand._
import wacc.backend.RealReg._
import wacc.backend.GenericReg._
import wacc.frontend.ast.SymbolTabled
import scala.annotation.tailrec
import scala.math.max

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

    private def codegenStmts(stmts: Seq[Stmt[SymbolTabled]], rids: LazyList[Int]): (Seq[Instr[GenericReg]], Int) = stmts match {
        case Skip :: stmts => codegenStmts(stmts, rid)
        // case (x : )
        
        case Declare(t, ident, rvalue) :: stmts => ???
        case Asgn(l, r) :: stmts => ???
        case Read(l) :: stmts => ???
        case Free(e) :: stmts => ???
        case Return(e) :: stmts => ???
        case Exit(e) :: stmts => ???
        case Print(e) :: stmts => ???
        case Println(e) :: stmts => ???
        case If(e, stmt1, stmt2) :: stmts => 
            val (instrs, op, rid1) = codegenExpr(e, rids)

            val (xinstrs, xrid) = codegenStmts(stmt1.stmts,rids.tail)
            val (yinstrs, yrid) = codegenStmts(stmt2.stmts,rids.tail)

            // TODO: find a way to make a label generator
            (instrs :+ Cmp(Generic(rid1),Imm(0)) :+ Jz() ++ xinstrs :+ Label() ++ yinstrs, )
        case While(e, stmt) :: stmts => ???
        case Begin(stmt) :: stmts => ???

        case Nil => (Nil, rid)
    }

    // TODO: StringLiteral
    // TODO: Len
    // TODO: Ord
    // TODO: Cha

    private def codegenExpr(expr: Expr.Expr, rid: Int): (Seq[Instr[GenericReg]], Dst[GenericReg], Int) = expr match {
        case Expr.IntLiteral(i) => (List(Mov(Generic(rid), Imm(i))), Generic(rid), rid + 1)
        case Expr.BoolLiteral(b) => (List(Mov(Generic(rid), Imm(if (b) 1 else 0))), Generic(rid), rid + 1)
        case Expr.CharLiteral(c) => (List(Mov(Generic(rid), Imm(c.toInt))), Generic(rid), rid + 1)


        case Expr.Not(e) =>
            val (instrs, op, rid1) = codegenExpr(e, rid)
            (instrs :+ Not(op), op, rid1)

        case Expr.Neg(e) =>
            val (instrs, op, rid1) = codegenExpr(e, rid)
            (instrs :+ Neg(op), op, rid1)

        case Expr.Add(e1, e2) =>
            val (instrs1, op1, rid1) = codegenExpr(e1, rid)
            val (instrs2, op2, rid2) = codegenExpr(e2, rid1)
            (instrs1 ++ instrs2 :+ Add(op1, op2), op1, rid2)
    }

    private def weight(expr: Expr.Expr): Int = expr match {
        case Expr.IntLiteral(_) => 1
        case Expr.BoolLiteral(_) => 1
        case Expr.CharLiteral(_) => 1
        case Expr.Not(e) => weight(e)
        case Expr.Neg(e) => weight(e)
        case Expr.Add(e1, e2) => max(weight(e1), weight(e2)) + 1
    } 
}