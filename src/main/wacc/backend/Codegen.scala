package wacc.backend

import wacc.frontend.ast.AST
import wacc.frontend.ast.Stmt
import wacc.frontend.ast.Expr
import wacc.backend.Instr._
import wacc.backend.Directive._
import wacc.backend.Operand._
import wacc.backend.RealReg._
import wacc.backend.GenericReg._
import wacc.frontend.ast.SymbolTabled
import scala.math.{max,min}
import wacc.frontend.ast.Func
import wacc.backend.RegisterAllocator.allocateRegisters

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

    def codegen(ast: AST): Seq[Instr[RealReg]] = preamable ++ allocatedProgram(ast) ++ epilogue

    private def allocatedProgram(ast: AST): Seq[Instr[RealReg]] = {
        allocateRegisters(codegenProgram(ast))
    }

    private def codegenProgram(ast: AST): Seq[Instr[GenericReg]] = {
        val rids = LazyList.from(0)
        val funcs = codegenFuncs(ast.funcs, rids)
        val (main, _) = codegenStmts(ast.stmts.stmts, rids)
        funcs ++ main
    }

    private def codegenFuncs(funcs: Seq[Func[SymbolTabled]], rids: LazyList[Int]): Seq[Instr[GenericReg]] = funcs match {
        case Nil => Nil
        case f :: fs => codegenFunc(f, rids) ++ codegenFuncs(fs, rids)
    }

    private def codegenFunc(func: Func[SymbolTabled], rids: LazyList[Int]): Seq[Instr[GenericReg]] = {
        val (stmts, reg) = codegenStmts(func.stmts.stmts, rids)
        List(Label(func.ident.ident)) ++ stmts ++ (reg match {
            case Some(r) => List(Mov(Return, r), Ret())
            case None => List(Ret())
        })
    }

    private var labelCount = 0
    private def generateLabel[T <: Reg[T]](): Label[T] = {
        val label = Label[T](s".L$labelCount")
        labelCount += 1
        label
    }

    private def codegenStmts(stmts: Seq[Stmt.Stmt[SymbolTabled]], rids: LazyList[Int]): (Seq[Instr[GenericReg]], Option[Dst[GenericReg]]) = stmts match {
        case Stmt.Skip :: stmts => codegenStmts(stmts, rids)
        
        case Stmt.Declare(t, ident, rvalue) :: stmts => ???
        case Stmt.Asgn(l, r) :: stmts => ???
        case Stmt.Read(l) :: stmts => ???
        case Stmt.Free(e) :: stmts => ???
        case Stmt.Return(e) :: _ =>
            val (instrs, rid) = codegenExpr(e,rids)
            (instrs, Some(rid))
        case Stmt.Exit(e) :: stmts => ???
        case Stmt.Print(e) :: stmts => ???
        case Stmt.Println(e) :: stmts => ???

        /* structure of if:
            expression
            jump to else if expression is false
            if body
            jump to end
            else body  
            end      
         */
        case Stmt.If(e, stmt1, stmt2) :: stmts => 
            val (instrs, rid) = codegenExpr(e, rids)

            // xrid and _ should refer to the same register
            val (xinstrs, xrid) = codegenStmts(stmt1.stmts,rids)
            val (yinstrs, _) = codegenStmts(stmt2.stmts,rids)

            val (zinstrs, zrid) = codegenStmts(stmts,rids.tail)

            val thenBranch:Label[GenericReg] = generateLabel()
            val elseBranch:Label[GenericReg] = generateLabel()

            // TODO: find a way to make a label generator
            // TODO: what should it actually return???
            ((instrs :+ Cmp(rid,Imm(0)) :+ Jz(elseBranch)) ++ (xinstrs :+ Jmp(thenBranch) :+ elseBranch) ++ (yinstrs :+ thenBranch) ++ zinstrs, zrid)

        /* structure for while:
            expression
            jump to end if expression false
            body
            jump to expression
            end
        */
        case Stmt.While(e, stmt) :: stmts => 
            val (instrs, rid) = codegenExpr(e, rids)
            val (xinstrs, xrid) = codegenStmts(stmt.stmts,rids)

            val (zinstrs, zrid) = codegenStmts(stmts,rids.tail)

            val start:Label[GenericReg] = generateLabel()
            val end:Label[GenericReg]   = generateLabel()

            (Seq(start) ++ (instrs :+ Cmp(rid,Imm(0)) :+ Jz(end)) ++ (xinstrs :+ Jmp(start) :+ end) ++ zinstrs, zrid)

        case Stmt.Begin(stmt) :: stmts => 
            val (instrs, xrid) = codegenStmts(stmt.stmts,rids)
            val (zinstrs, zrid) = codegenStmts(stmts,rids.tail)
            (instrs ++ zinstrs, zrid)

        case Nil => (Nil, None)
    }

    // TODO: StringLiteral
    // TODO: Len
    // TODO: Ord
    // TODO: Chr
    // TODO: Identifier
    // TODO: Pair Literal
    // TODO: Array Element
    // TODO: Fst
    // TODO: Snd
    // TODO: ArrayLiteral
    // TODO: Newpair

    def codegenExpr(expr: Expr.Expr, rids: LazyList[Int]): (Seq[Instr[GenericReg]], Reg[GenericReg]) = expr match {
        case Expr.IntLiteral(i) => codegenLiteral(i, rids)
        case Expr.BoolLiteral(b) => codegenLiteral(if (b) 1 else 0, rids)
        case Expr.CharLiteral(c) => codegenLiteral(c.toInt, rids)
        case Expr.StrLiteral(s) => ???
        case Expr.PairLiteral(p) => ???
        case Expr.Identifier(i) => ???
        case Expr.ArrayElem(i,es) => ???

        case Expr.Not(e) => codegenUnary(e, Not(_), rids)
        case Expr.Neg(e) => codegenUnary(e, Neg(_), rids)
        case Expr.Len(e) => ???
        case Expr.Ord(e) => ???
        case Expr.Chr(e) => ???

        case Expr.Add(e1, e2) => codegenBinary(e1, e2, Add(_, _), rids)
        case Expr.Sub(e1, e2) => codegenBinary(e1, e2, Sub(_, _), rids)
        case Expr.Mul(e1, e2) => codegenBinary(e1, e2, (x, y) => IMul(x, Some(y)), rids)
        
        case Expr.Div(e1, e2) => codegenDiv(e1, e2, true, rids)
        case Expr.Mod(e1, e2) => codegenDiv(e1, e2, false, rids)
        /* implementation of comparisons:
            evaluate expression
            if success jump to y
            0 is stored into reg
            jump to end
            y:
            1 is stored into reg
            end
        */
        case Expr.Greater(e1, e2) => codegenCompare(e1, e2, Jg(_), None, rids)
        case Expr.GreaterEq(e1, e2) => codegenCompare(e1, e2, Jg(_), Some(Jz(_)), rids)
        case Expr.Less(e1, e2) => codegenCompare(e1, e2, Jl(_), None, rids)
        case Expr.LessEq(e1, e2) => codegenCompare(e1, e2, Jl(_), Some(Jz(_)), rids)
        case Expr.Eq(e1, e2) => codegenCompare(e1, e2, Jz(_), None, rids)
        case Expr.Neq(e1, e2) => codegenCompare(e1, e2, Jnz(_), None, rids)
        
        case Expr.And(e1, e2) => codegenBinary(e1,e2,And(_,_),rids)
        case Expr.Or(e1,e2) => codegenBinary(e1,e2,Or(_,_),rids)

        case Expr.Fst(e) => ???
        case Expr.Snd(e) => ???
        case Expr.ArrayLiter(es) => ???
        case Expr.NewPair(e1, e2) => ???

        // NOTE: result is pushed immediately
        // so we dont need to keep any registers
        // TODO: only works if PUSH and POP instructions follows a stack style
        case Expr.Call(ident, es) =>
            var instrs: Seq[Instr[GenericReg]] = Nil
            for (e <- es.reverse) {
                val (instr, dst) = codegenExpr(e,rids)
                instrs = instrs ++ instr :+ Push(dst)
            }
            (instrs :+ Call(ident.ident), Return) 
    }

    private def codegenLiteral(v: Int, rids: LazyList[Int]): (Seq[Instr[GenericReg]], Reg[GenericReg]) = 
        (List(Mov(Generic(rids.head), Imm(v))), Generic(rids.head))

    private def codegenUnary(e: Expr.Expr, instr: Dst[GenericReg] => Instr[GenericReg], rids: LazyList[Int]): (Seq[Instr[GenericReg]], Reg[GenericReg]) = 
        val (instrs, op) = codegenExpr(e, rids)
        (instrs :+ instr(op), op)

    private def codegenBinary(e1: Expr.Expr, e2: Expr.Expr, instr: (Dst[GenericReg], Dst[GenericReg]) => Instr[GenericReg], rids: LazyList[Int]): (Seq[Instr[GenericReg]], Reg[GenericReg]) = 
        if (weight(e1) > weight(e2)) {
            val (instrs1, op1) = codegenExpr(e1, rids)
            val (instrs2, op2) = codegenExpr(e2, rids.tail)
            (instrs1 ++ instrs2 :+ instr(op1, op2), op1)
        } else {
            val (instrs1, op1) = codegenExpr(e2, rids.tail.head #:: rids.head #:: rids.tail.tail)
            val (instrs2, op2) = codegenExpr(e1, rids.head #:: rids.tail)
            (instrs1 ++ instrs2 :+ instr(op1, op2), op1)
        }
    
    private def codegenCompare(e1: Expr.Expr, e2: Expr.Expr, instr: (Label[GenericReg]) => Instr[GenericReg], instr2: Option[(Label[GenericReg]) => Instr[GenericReg]], rids: LazyList[Int]):  (Seq[Instr[GenericReg]], Reg[GenericReg]) =
            // TODO: check that the findla return register should be op
            // op is usually used to store the final result, but Cmp does not store anything
            // so I just reused it to store the compare results
            val (instrs, op) = codegenBinary(e1, e2, Cmp(_,_), rids)

            val end:Label[GenericReg] = generateLabel()
            val success:Label[GenericReg] = generateLabel()

            instr2 match {
                case Some(i) => (instrs :+ instr(success) :+ i(success) :+ Mov(op,Imm(0)):+ Jmp(end) :+ success :+ Mov(op,Imm(1)) :+ end, op) 
                case None    => (instrs :+ instr(success) :+ Mov(op,Imm(0)):+ Jmp(end) :+ success :+ Mov(op,Imm(1)) :+ end, op) 
            }

    private def codegenDiv(e1: Expr.Expr, e2: Expr.Expr, div: Boolean, rids: LazyList[Int]):  (Seq[Instr[GenericReg]], Reg[GenericReg]) = {
            val (i1, d1) = codegenExpr(e1, rids)
            val (i2, d2) = codegenExpr(e2, rids.tail)
            val reg = Generic(rids.head)
            (i1 ++ i2 ++ List(Push(Return), Push(Remainder), Mov(Return, d1), Mov(Remainder, MemoryBase(d1, Imm(4))), Div(d2), Mov(reg, if(div) Return else Remainder), Pop(Remainder), Pop(Return)), reg)
    }   

    // TODO: for abinary operation, we should find the min between evaluating the 2 expressions
    // under different order.
    private def weight(expr: Expr.Expr): Int = expr match {
        case Expr.IntLiteral(_) => 1
        case Expr.BoolLiteral(_) => 1
        case Expr.CharLiteral(_) => 1
        case Expr.StrLiteral(e) => ???
        case Expr.Len(e) => ???
        case Expr.Ord(e) => ???
        case Expr.Chr(e) => ???
        case Expr.Identifier(e) => ???
        case Expr.PairLiteral(pos) => ???
        case Expr.ArrayElem(ident,e) => ???
        case Expr.Fst(e) => ???
        case Expr.Snd(e) => ???
        case Expr.ArrayLiter(es) => ???
        case Expr.NewPair(e1, e2) => ???
        case Expr.Not(e) => weight(e)
        case Expr.Neg(e) => weight(e)
        case Expr.Add(e1, e2) => binaryWeight(e1, e2)
        case Expr.Sub(e1, e2) => binaryWeight(e1, e2)
        case Expr.Mul(e1, e2) => binaryWeight(e1, e2)
        case Expr.Div(e1, e2) => binaryWeight(e1, e2)
        case Expr.Mod(e1, e2) => binaryWeight(e1, e2)
        case Expr.Greater(e1, e2) => binaryWeight(e1, e2)
        case Expr.GreaterEq(e1, e2) => binaryWeight(e1, e2)
        case Expr.Less(e1, e2) => binaryWeight(e1, e2)
        case Expr.LessEq(e1, e2) => binaryWeight(e1, e2)
        case Expr.Eq(e1, e2) => binaryWeight(e1, e2)
        case Expr.Neq(e1, e2) => binaryWeight(e1, e2)
        case Expr.And(e1, e2) => binaryWeight(e1, e2)
        case Expr.Or(e1, e2) => binaryWeight(e1, e2)

        /** for now, has to be from e1 -> en, since thats the order we push the params
        */
        case Expr.Call(_, es) => 
            var ret = 0
            for (e <- es) {
                ret = max(ret, weight(e))
            }
            ret
    } 

    private def binaryWeight(e1: Expr.Expr, e2: Expr.Expr): Int =
        val w1 = weight(e1);
        val w2 = weight(e2);
        max(w1, w2) + (if (w1 == w2) 1 else 0)
}