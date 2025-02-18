package wacc.backend

import wacc.frontend.ast.AST
import wacc.backend.Instr._
import wacc.backend.Directive._
import wacc.backend.Operand._
import wacc.backend.RealReg._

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

    def codegen(ast: AST): Seq[Instr[RealReg]] = preamable ++ codegenProgram(ast) //++ epilogue

    private def codegenProgram(ast: AST): Seq[Instr[RealReg]] = ???
}