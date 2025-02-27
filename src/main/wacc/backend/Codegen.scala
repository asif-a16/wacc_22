package wacc.backend

import wacc.frontend.ast.AST
import wacc.frontend.ast.Stmt
import wacc.frontend.ast.Expr
import wacc.backend.Instr._
import wacc.backend.Operand._
import wacc.backend.GenericReg._
import wacc.backend.Size._
import wacc.frontend.ast.SymbolTabled
import wacc.frontend.ast.Func
import wacc.backend.RegisterAllocator.allocateRegisters
import wacc.frontend.ast.Type
import wacc.frontend.ast.SymbolTable

import scala.math.max
import wacc.frontend.ast.Type._
import wacc.frontend.ast.Ident
import wacc.frontend.ast.Type.TArray

object codegen {

  /** Generates the code for the given AST.
    * @param ast
    *   The abstract syntax tree to generate code for.
    * @return
    *   A sequence of instructions representing the generated code.
    */
  def codegen(ast: AST): Seq[Instr[RealReg]] = {
    given CodegenCtx()
    val instrs = allocatedProgram(ast)
    Linker.preamable ++ instrs ++ Linker.epilogue
  }

  /** Allocates registers for the given AST.
    * @param ast
    *   The abstract syntax tree to allocate registers for.
    * @param ctx
    *   The code generation context.
    * @return
    *   A sequence of instructions with allocated registers.
    */
  private def allocatedProgram(
      ast: AST
  )(using CodegenCtx): Seq[Instr[RealReg]] = {
    allocateRegisters(codegenProgram(ast))
  }

  /** Generates the code for the given AST.
    * @param ast
    *   The abstract syntax tree to generate code for.
    * @param ctx
    *   The code generation context.
    * @return
    *   A sequence of instructions representing the generated code.
    */
  private def codegenProgram(
      ast: AST
  )(using ctx: CodegenCtx): Seq[Instr[GenericReg]] = {
    val rids = LazyList.from(0)
    val funcs = codegenFuncs(ast.funcs, rids)
    val (main, _) = codegenStmts(ast.stmts.stmts, ast.stmts.table, rids)
    funcs ++ codegenSaves(ctx.getUsedRegs, main) :+ Ret()
  }

  /** Generates the code for the given functions.
    * @param funcs
    *   The functions to generate code for.
    * @param rids
    *   A lazy list of register IDs.
    * @param ctx
    *   The code generation context.
    * @return
    *   A sequence of instructions representing the generated code for the
    *   functions.
    */
  private def codegenFuncs(
      funcs: Seq[Func[SymbolTabled]],
      rids: LazyList[Int]
  )(using CodegenCtx): Seq[Instr[GenericReg]] = funcs match {
    case Nil     => Nil
    case f :: fs => codegenFunc(f, rids) ++ codegenFuncs(fs, rids)
  }

  /** Generates the code for the given function.
    * @param func
    *   The function to generate code for.
    * @param rids
    *   A lazy list of register IDs.
    * @param ctx
    *   The code generation context.
    * @return
    *   A sequence of instructions representing the generated code for the
    *   function.
    */
  private def codegenFunc(
      func: Func[SymbolTabled],
      rids: LazyList[Int]
  )(using CodegenCtx): Seq[Instr[GenericReg]] = {
    val (stmts, reg) = codegenStmts(func.stmts.stmts, func.stmts.table, rids)
    List(Label(func.ident.ident)) ++ stmts ++ (reg match {
      case Some(r) => List(Mov(Return(), r), Ret())
      case None    => List(Ret())
    })
  }

  /** Generates a sequence of instructions to save and restore the state of the
    * given registers.
    *
    * This method creates a sequence of instructions that first saves the state
    * of the provided registers (`regs`) onto the stack, then includes the
    * provided inner instructions (`inner`), and finally restores the state of
    * the registers from the stack.
    *
    * @param regs
    *   A sequence of `GenericReg` representing the registers to be saved and
    *   restored.
    * @param inner
    *   A sequence of `Instr[GenericReg]` representing the inner instructions to
    *   be executed between the save and restore operations.
    * @return
    *   A sequence of `Instr[GenericReg]` representing the complete set of
    *   instructions including saving the registers, executing the inner
    *   instructions, and restoring the registers.
    */
  private def codegenSaves(
      regs: Seq[GenericReg],
      inner: Seq[Instr[GenericReg]]
  ): Seq[Instr[GenericReg]] = {
    val instrs = List.newBuilder[Instr[GenericReg]]
    instrs += Push(BasePointer())
    if (regs.size == 1) {
      instrs += Push(regs.head)
    } else if (regs.size > 1) {
      // Total size
      val size = regs.foldLeft(0)((x, r) => x + r.size.size)
      instrs += Sub(StackPointer(), Imm(size))
      var curr = 0
      for (r <- regs) {
        instrs += Mov(
          MType(MemoryBase(StackPointer(), Imm(curr))),
          r
        )
        curr += r.size.size
      }
      instrs += Mov(BasePointer(), StackPointer(), Some(Size.QWORD))
    }
    instrs ++= inner
    if (regs.size == 1) {
      instrs += Pop(regs.head)
    } else if (regs.size > 1) {
      var curr = 0
      for (r <- regs) {
        instrs += Mov(
          r,
          MType(MemoryBase(StackPointer(), Imm(curr))),
          Some(Size.QWORD)
        )
        curr += r.size.size
      }
      instrs += Add(StackPointer(), Imm(curr))
    }
    instrs += Pop(BasePointer())
    instrs.result
  }

  /** Generates the code for the given statements.
    * @param stmts
    *   The statements to generate code for.
    * @param st
    *   The symbol table.
    * @param rids
    *   A lazy list of register IDs.
    * @param ctx
    *   The code generation context.
    * @return
    *   A tuple containing a sequence of instructions and an optional
    *   destination register.
    */
  private def codegenStmts(
      stmts: Seq[Stmt.Stmt[SymbolTabled]],
      st: SymbolTable,
      rids: LazyList[Int]
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Option[Dst[GenericReg]]) =
    stmts match {
      case Stmt.Skip :: stmts => codegenStmts(stmts, st, rids)

      case Stmt.Declare(t, ident, rvalue) :: stmts =>
        // TODO: eliminate magic numbers
        t match {
          case TArray(t2) => 
            ctx.arrElemSize = typeSize(t2)
            ctx.arrElemSizes += (ident -> ctx.arrElemSize)
          case TPair(tx,ty) =>
            ctx.pairFstSize = typeSize(tx)
            ctx.pairSndSize = typeSize(ty)
            ctx.pairElemSizes += (ident -> (ctx.pairFstSize,ctx.pairSndSize))
          case _ => // does nothing
        }
        ctx.ident = ident
        val (instrs, reg) = codegenExpr(rvalue, rids)
        val loc = Generic(rids.head)
        val allocInstr = codegenLoadToReg(loc, reg)
        ctx.varLocations += (ident -> loc)
        val (restInstrs, restReg) = codegenStmts(stmts, st, rids.tail)
        (instrs ++ List(allocInstr) ++ restInstrs, restReg)

      case Stmt.Asgn(l, r) :: stmts =>
        val (rInstrs, rReg) = codegenExpr(r, rids)
        val lInstr = l match {
          case Expr.Identifier(ident) =>
            Mov(ctx.varLocations(ident), rReg)
          case Expr.ArrayElem(ident, es) =>
            val (instr, reg) = codegenExpr(l, rids.tail)
            Mov(MemoryBase(reg.asInstanceOf[GenericReg]), rReg)
          // case Expr.PairElem(pairElem) => ??? // Handle pair element assignment
          case _ => throw new Exception("Invalid assignment")
        }
        val (restInstrs, restReg) = codegenStmts(stmts, st, rids.tail)
        (rInstrs ++ List(lInstr) ++ restInstrs, restReg)

      case (p: Stmt.Print) :: stmts =>
        val instrs = codegenPrint(p.t, p.e, rids)
        val (restInstrs, restReg) = codegenStmts(stmts, st, rids)
        (instrs ++ restInstrs, restReg)
      case (p: Stmt.Println) :: stmts =>
        ctx.setPrintln()
        val instrs = codegenPrint(p.t, p.e, rids)
        val (restInstrs, restReg) = codegenStmts(stmts, st, rids)
        ((instrs :+ Call("_println")) ++ restInstrs, restReg)

      case (r: Stmt.Read) :: stmts =>
        val (instr, reg) = r.t match {
          case Type.TInt(_) =>
            ctx.setReadi()
            (Call[GenericReg]("_readi"), Return(DWORD))
          case Type.TChar(_) =>
            ctx.setReadc();
            (Call[GenericReg]("_readc"), Return(BYTE))
          case _ => throw new Exception("Invalid read type")
        }
        val (load, save) = r.l match {
          case Expr.Identifier(ident) =>
            val o = ctx.varLocations(ident)
            (codegenLoadToReg(DestinationIndex(reg.size), o), Mov(o, reg))
          case _ => throw new Exception("Invalid read location")
        }
        val (restInstrs, restReg) = codegenStmts(stmts, st, rids)
        (Seq(load, instr, save) ++ restInstrs, restReg)
      // TODO: implement freeing
      case Stmt.Free(e) :: stmts => throw new Exception("freeing unimplemented")

      case Stmt.Return(e) :: _ =>
        val (instrs, rid) = codegenExpr(e, rids)
        (instrs, Some(rid))
      case Stmt.Exit(e) :: _ =>
        ctx.setExit()
        val instrs = codegenBuiltin(e, rids, "_exit", QWORD)
        (instrs, None)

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
        val (xinstrs, xrid) = codegenStmts(stmt1.stmts, st, rids.tail)
        val (yinstrs, _) = codegenStmts(stmt2.stmts, st, rids.tail)

        val (zinstrs, zrid) = codegenStmts(stmts, st, rids.tail)

        val thenBranch: Label[GenericReg] = ctx.generateLabel()
        val elseBranch: Label[GenericReg] = ctx.generateLabel()

        e match {
          // case Expr.Eq(Expr.Identifier(i1), Expr.Identifier(i2)) =>
          //   val loc1 = ctx.varLocations(i1)
          //   val loc2 = ctx.varLocations(i2)
          //   (
          //     (instrs :+ Cmp(loc1, loc2) :+ Je(elseBranch)) ++ (xinstrs :+ Jmp(
          //       thenBranch
          //     ) :+ elseBranch) ++ (yinstrs :+ thenBranch) ++ zinstrs,
          //     zrid
          //   )
          case _ =>
            // TODO: what should it actually return???
            // those who know
            (
              (instrs :+ Cmp(rid, Imm(0)) :+ Je(elseBranch)) ++ (xinstrs :+ Jmp(
                thenBranch
              ) :+ elseBranch) ++ (yinstrs :+ thenBranch) ++ zinstrs,
              zrid
            )
        }

      /* structure for while:
            expression
            jump to end if expression false
            body
            jump to expression
            end
       */
      case Stmt.While(e, stmt) :: stmts =>
        val (instrs, rid) = codegenExpr(e, rids)
        val (xinstrs, xrid) = codegenStmts(stmt.stmts, st, rids.tail)

        val (zinstrs, zrid) = codegenStmts(stmts, st, rids.tail)

        val start: Label[GenericReg] = ctx.generateLabel()
        val end: Label[GenericReg] = ctx.generateLabel()

        (
          Seq(start) ++ (instrs :+ Cmp(rid, Imm(0)) :+ Je(
            end
          )) ++ (xinstrs :+ Jmp(start) :+ end) ++ zinstrs,
          zrid
        )

      case (x @ Stmt.Begin(stmt)) :: stmts =>
        val (saveInstrs, restoreInstrs) = x.redefiner match {
          case Some(v) =>
            (Seq(Push(ctx.varLocations(v))), Seq(Pop(ctx.varLocations(v))))
          case None =>
            (Seq.empty[Instr[GenericReg]], Seq.empty[Instr[GenericReg]])
        }

        // Save varLocations before entering the block
        val oldVarLocations = ctx.varLocations.clone()
        val (instrs, xrid) = codegenStmts(stmt.stmts, stmt.table, rids)
        ctx.varLocations = oldVarLocations
        val (zinstrs, zrid) = codegenStmts(stmts, st, rids.tail)

        (saveInstrs ++ instrs ++ restoreInstrs ++ zinstrs, zrid)

      case Nil => (List(Mov(Return(), Imm(0))), None)
    }

  /** Generates the code for the given print statement.
    * @param t
    *   The type of the expression to print.
    * @param e
    *   The expression to print.
    * @param rids
    *   A lazy list of register IDs.
    * @param ctx
    *   The code generation context.
    * @return
    *   A sequence of instructions representing the print statement.
    */
  def codegenPrint(t: Type.Type, e: Expr.Expr, rids: LazyList[Int])(using
      ctx: CodegenCtx
  ): Seq[Instr[GenericReg]] = {
    t match {
      case Type.TInt(_) =>
        ctx.setPrinti()
        codegenBuiltin(e, rids, "_printi", DWORD)
      case Type.TBool(_) =>
        ctx.setPrintb()
        codegenBuiltin(e, rids, "_printb", BYTE)
      case Type.TChar(_) =>
        ctx.setPrintc()
        codegenBuiltin(e, rids, "_printc", BYTE)
      case Type.TString(_) =>
        ctx.setPrints()
        codegenBuiltin(e, rids, "_prints", QWORD)
      case _ => throw new Exception("Invalid print type")
    }
  }

  /** Generates the code for the given built-in function call.
    * @param e
    *   The expression to pass as an argument to the built-in function.
    * @param rids
    *   A lazy list of register IDs.
    * @param builtin
    *   The name of the built-in function.
    * @param ctx
    *   The code generation context.
    * @return
    *   A sequence of instructions representing the built-in function call.
    */
  def codegenBuiltin(
      e: Expr.Expr,
      rids: LazyList[Int],
      builtin: String,
      size: Size
  )(using
      CodegenCtx
  ): Seq[Instr[GenericReg]] =
    val (instrs, reg) = codegenExpr(e, rids)
    instrs :+ codegenLoadToReg(DestinationIndex(size), reg) :+ Call(builtin)

  /** Generates the code to load a value into a register.
    * @param dst
    *   The destination register.
    * @param src
    *   The source operand.
    * @return
    *   An instruction to load the value into the register.
    */
  def codegenLoadToReg(
      dst: Dst[GenericReg],
      src: Dst[GenericReg]
  ): Instr[GenericReg] =
    src match {
      case x: MemoryOperand[GenericReg] => Lea(dst, x)
      case _                            => Mov(dst, src)
    }

  /** Returns the element size of of elem of type t
    * @param t
    *   The type of the elem
    * @return
    *   Size in Byte of the elem
    */
  def typeSize(
    t: Type
  ): Int = t match {
    case TInt(_) => 4
    case TBool(_) => 1
    case TChar(_) => 1
    case TString(_) => 8 // treating strings like a list 
    case TArray(_) => 8  // 8 as that is the size of the pointers
    case TPair(_,_) => 8
    case TErasedPair => 8
    case _ => throw new Exception("invalid type in array or pair")
  }

  // TODO: Len
  // TODO: Pair Literal
  // TODO: Fst
  // TODO: Snd
  // TODO: Newpair
  /** Generates the code for the given expression.
    * @param expr
    *   The expression to generate code for.
    * @param rids
    *   A lazy list of register IDs.
    * @param ctx
    *   The code generation context.
    * @return
    *   A tuple containing a sequence of instructions and the destination
    *   register.
    */
  def codegenExpr(
      expr: Expr.Expr,
      rids: LazyList[Int]
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) =
    expr match {
      case Expr.IntLiteral(i)  => codegenLiteral(i, rids)
      case Expr.BoolLiteral(b) => codegenLiteral(if (b) 1 else 0, rids)
      case Expr.CharLiteral(c) => codegenLiteral(c.toInt, rids)
      case Expr.StrLiteral(s) =>
        val label = ctx.addStringToPool(s)
        (Nil, MemoryBase(InstructionPointer(), label))

      case Expr.PairLiteral(p) =>
        throw new Exception("pairLiteral unimplemented")
      case Expr.Identifier(i) => (Nil, ctx.varLocations(i))

      case Expr.ArrayElem(i, es) => codegenArrayElem(i, es, rids)

      case Expr.Not(e) => codegenUnary(e, Not(_), rids)
      case Expr.Neg(e) => codegenUnary(e, Neg(_), rids)
      case Expr.Len(e) => throw new Exception("len unimplemented")
      case Expr.Ord(e) => codegenExpr(e, rids)
      case Expr.Chr(e) => codegenExpr(e, rids)

      case Expr.Add(e1, e2) => codegenBinary(e1, e2, Add(_, _), rids)
      case Expr.Sub(e1, e2) => codegenBinary(e1, e2, Sub(_, _), rids)
      case Expr.Mul(e1, e2) =>
        codegenBinary(e1, e2, (x, y) => IMul(x, Some(y)), rids)

      case Expr.Div(e1, e2)     => codegenDiv(e1, e2, true, rids)
      case Expr.Mod(e1, e2)     => codegenDiv(e1, e2, false, rids)
      case Expr.Greater(e1, e2) => codegenCompare(e1, e2, Jg(_), None, rids)
      case Expr.GreaterEq(e2, e1) =>
        codegenCompare(e1, e2, Jg(_), Some(Je(_)), rids)
      case Expr.Less(e1, e2) => codegenCompare(e1, e2, Jl(_), None, rids)
      case Expr.LessEq(e1, e2) =>
        codegenCompare(e2, e1, Jl(_), Some(Je(_)), rids)
      case Expr.Eq(e1, e2)  => codegenCompare(e1, e2, Je(_), None, rids)
      case Expr.Neq(e1, e2) => codegenCompare(e1, e2, Jnz(_), None, rids)

      case Expr.And(e1, e2) => codegenBoolean(e1, e2, true, rids)
      case Expr.Or(e1, e2)  => codegenBoolean(e1, e2, false, rids)

      case Expr.Fst(e)          => throw new Exception("fst unimplemented")
      case Expr.Snd(e)          => throw new Exception("snd unimplemented")
      case Expr.ArrayLiter(es)  => codegenArrayLiter(es, rids)
      case Expr.NewPair(e1, e2) => codegenNewPair(e1, e2, rids)

      // NOTE: result is pushed immediately
      // so we dont need to keep any registers
      // TODO: only works if PUSH and POP instructions follows a stack style
      case Expr.Call(ident, es) =>
        var instrs: Seq[Instr[GenericReg]] = Nil
        for (e <- es.reverse) {
          val (instr, dst) = codegenExpr(e, rids)
          instrs = instrs ++ instr :+ Push(dst)
        }
        (instrs :+ Call(ident.ident), Return())

      case _ => throw new Exception("invalid expression for codegen")
    }

  /** Generates the code for a literal value.
    * @param v
    *   The literal value.
    * @param rids
    *   A lazy list of register IDs.
    * @param ctx
    *   The code generation context.
    * @return
    *   A tuple containing a sequence of instructions and the destination
    *   register.
    */
  private def codegenLiteral(
      v: Int,
      rids: LazyList[Int]
  )(using CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) =
    (List(Mov(Generic(rids.head), Imm(v))), Generic(rids.head))

  /** Generates the code for a unary expression.
    * @param e
    *   The expression to generate code for.
    * @param instr
    *   The instruction to apply to the expression.
    * @param rids
    *   A lazy list of register IDs.
    * @param ctx
    *   The code generation context.
    * @return
    *   A tuple containing a sequence of instructions and the destination
    *   register.
    */
  private def codegenUnary(
      e: Expr.Expr,
      instr: Dst[GenericReg] => Instr[GenericReg],
      rids: LazyList[Int]
  )(using CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) =
    val (instrs, op) = codegenExpr(e, rids)
    (instrs :+ instr(op), op)

  /** Generates the code for a binary expression.
    * @param e1
    *   The first expression.
    * @param e2
    *   The second expression.
    * @param instr
    *   The instruction to apply to the expressions.
    * @param rids
    *   A lazy list of register IDs.
    * @param ctx
    *   The code generation context.
    * @return
    *   A tuple containing a sequence of instructions and the destination
    *   register.
    */
  private def codegenBinary(
      e1: Expr.Expr,
      e2: Expr.Expr,
      instr: (Dst[GenericReg], Dst[GenericReg]) => Instr[GenericReg],
      rids: LazyList[Int]
  )(using CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) =
    if (weight(e1) > weight(e2)) {
      val (instrs1, op1) = codegenExpr(e1, rids)
      val (instrs2, op2) = codegenExpr(e2, rids.tail)
      (instrs1 ++ instrs2 :+ instr(op2, op1), op2)
    } else {
      val (instrs1, op1) =
        codegenExpr(e2, rids.tail.head #:: rids.head #:: rids.tail.tail)
      val (instrs2, op2) = codegenExpr(e1, rids.head #:: rids.tail)
      (instrs1 ++ instrs2 :+ instr(op2, op1), op2)
    }

    /** Generates code for boolean expressions.
      *
      * @param e1
      *   The first boolean expression.
      * @param e2
      *   The second boolean expression.
      * @param all
      *   If true, generates code for logical AND; otherwise, generates code for
      *   logical OR.
      * @param rids
      *   A lazy list of register IDs.
      * @param ctx
      *   The code generation context.
      * @return
      *   A tuple containing the sequence of generated instructions and the
      *   destination register.
      */
  private def codegenBoolean(
      e1: Expr.Expr,
      e2: Expr.Expr,
      all: Boolean,
      rids: LazyList[Int]
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) = {
    val (instrs1, op1, instrs2, op2) =
      if (weight(e1) > weight(e2)) {
        val (i1, o1) = codegenExpr(e1, rids)
        val (i2, o2) = codegenExpr(e2, rids.tail)
        (i1, o1, i2, o2)
      } else {
        val (i1, o1) =
          codegenExpr(e2, rids.tail.head #:: rids.head #:: rids.tail.tail)
        val (i2, o2) = codegenExpr(e1, rids.head #:: rids.tail)
        (i1, o1, i2, o2)
      }
    val label = ctx.generateLabel()
    val is = List(
      Cmp(op1, Imm(1)),
      if (all) Jne(label) else Je(label),
      Cmp(op2, Imm(1)),
      label,
      Sete(op1.forceSize(BYTE))
    )
    (instrs1 ++ instrs2 ++ is, op1.forceSize(BYTE))
  }

  /** Generates the code for comparing two expressions.
    *
    * The implementation follows these steps:
    *
    * <ol>
    *
    * <li>Evaluate the first expression.</li>
    *
    * <li>Evaluate the second expression.</li>
    *
    * <li>If the comparison is successful, jump to label `y`.</li>
    *
    * <li>Store 0 into the register if the comparison fails.</li>
    *
    * <li>Jump to the end label.</li>
    *
    * <li>At label `y`, store 1 into the register.</li>
    *
    * <li>Continue to the end label.</li>
    *
    * </ol>
    *
    * @param e1
    *   The first expression to compare.
    * @param e2
    *   The second expression to compare.
    * @param instr
    *   The instruction to execute if the comparison is successful.
    * @param instr2
    *   An optional instruction to execute if the comparison fails.
    * @param rids
    *   A lazy list of register IDs.
    * @param ctx
    *   The code generation context.
    * @return
    *   A tuple containing a sequence of instructions and the destination
    *   register.
    */
  private def codegenCompare(
      e1: Expr.Expr,
      e2: Expr.Expr,
      instr: (Label[GenericReg]) => Instr[GenericReg],
      instr2: Option[(Label[GenericReg]) => Instr[GenericReg]],
      rids: LazyList[Int]
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) =
    // TODO: check that the findla return register should be op
    // op is usually used to store the final result, but Cmp does not store anything
    // so I just reused it to store the compare results
    // val (instrs, op) = codegenBinary(e2, e1, Cmp(_, _), rids)
    val op = Generic(rids.head)
    val (instr1, op1) = codegenExpr(e1, rids.tail)
    val (instr3, op3) = codegenExpr(e2, rids.tail.tail)
    val instrs = instr1 ++ instr3 :+ Cmp(op1, op3)

    val end: Label[GenericReg] = ctx.generateLabel()
    val success: Label[GenericReg] = ctx.generateLabel()

    instr2 match {
      case Some(i) =>
        (
          instrs :+ instr(success) :+ i(success) :+ Mov(op, Imm(0)) :+ Jmp(
            end
          ) :+ success :+ Mov(op, Imm(1)) :+ end,
          op
        )
      case None =>
        (
          instrs :+ instr(success) :+ Mov(op, Imm(0)) :+ Jmp(
            end
          ) :+ success :+ Mov(op, Imm(1)) :+ end,
          op
        )
    }

  /** Generates the code for a division or modulus operation.
    * @param e1
    *   The first expression.
    * @param e2
    *   The second expression.
    * @param div
    *   True if the operation is a division, false if it is a modulus.
    * @param rids
    *   A lazy list of register IDs.
    * @param ctx
    *   The code generation context.
    * @return
    *   A tuple containing a sequence of instructions and the destination
    *   register.
    */
  private def codegenDiv(
      e1: Expr.Expr,
      e2: Expr.Expr,
      div: Boolean,
      rids: LazyList[Int]
  )(using CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) = {
    // TODO: do we need to think about the order in which e1 and e2 are evaluated for max register effeciency?
    val (i1, d1) = codegenExpr(e1, rids)
    if (!d1.isInstanceOf[Reg[GenericReg]])
      throw new Exception("Cannot divide by memory")
    val (i2, d2) = codegenExpr(e2, rids.tail)
    val reg = Generic(rids.head)
    (
      i1 ++ i2 ++ List(
        Push(Return()),
        Push(Remainder()),
        Mov(Return(), d1),
        Mov(Remainder(), MemoryBase(d1.asInstanceOf[Reg[GenericReg]], Imm(4))),
        Div(d2),
        Mov(reg, if (div) Return() else Remainder()),
        Pop(Remainder()),
        Pop(Return())
      ),
      reg
    )
  }

  /** Generates the code for declaring an arrayLiter.
    * @param es
    *   List of array elements.
    * @param rids
    *   A lazy list of register IDs.
    * @param ctx
    *   The code generation context.
    * @return
    *   A tuple containing a sequence of instructions and the destination
    *   register.
    */
  private def codegenArrayLiter(
      es: List[Expr.Expr],
      rids: LazyList[Int]
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) = {
    // TODO: could Identifier potentially repeat? or is it checked in semantic check
    val loc = Generic(rids.head)
    val elemSize = ctx.arrElemSize
    var instrs: Seq[Instr[GenericReg]] = Seq(
      Mov(DestinationIndex(), Imm(es.size * elemSize)),
      Call("_malloc"),
      Mov(loc, Return()),
      Mov(DestinationIndex(), Imm(8)),
      Call("_malloc")
    )
    ctx.arrSizeLocations += (ctx.ident -> MemoryBase(Return()))
    for ((e, index) <- es.zipWithIndex) {
      val (instr, reg) = codegenExpr(e, rids.tail)
      instrs =
        instrs ++ instr :+ Mov(MemoryBase(loc, Imm(index * elemSize)), reg)
    }
    (instrs, loc)
  }

  /** Generates the code for declaring an arrayLiter.
    * @param i
    *   Identifier of the array
    * @param es
    *   List of indices.
    * @param rids
    *   A lazy list of register IDs.
    * @param ctx
    *   The code generation context.
    * @return
    *   A tuple containing a sequence of instructions and the destination
    *   register.
    */
  private def codegenArrayElem(
      i: Ident,
      es: List[Expr.Expr],
      rids: LazyList[Int]
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) = {
    val loc = Generic(rids.head)
    var instrs: Seq[Instr[GenericReg]] = Seq()
    var arr = ctx.varLocations(i)
    for (e <- es) {
      val (instr, reg) = codegenExpr(e, rids.tail)
      instrs = instrs ++ instr :+ Mov(
        loc,
        MemoryBaseIndex(
          arr.asInstanceOf[GenericReg],
          reg.asInstanceOf[GenericReg],
          Imm(ctx.arrElemSizes(i))
        )
      )
      arr = loc
    }
    (instrs, loc)
  }

  /** Generates the code for declaring a newPair.
   * @param e1
   *  Fst expression of the pair.
   * @param e2
   *  Snd expression of the pair.
   * @param rids
   *  A lazy list of register IDs.
   * @param ctx
   *  The code generation context.
   * @return
   *  A tuple containing a sequence of instructions and the destination
   *  register.
   */
  private def codegenNewPair(
    e1: Expr.Expr,
    e2: Expr.Expr,
    rids: LazyList[Int]
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) = {
    val fstSize = ctx.pairFstSize
    val sndSize = ctx.pairSndSize
    val loc = Generic(rids.head)
    val instrs: Seq[Instr[GenericReg]] = Seq(
      Mov(DestinationIndex(), Imm(fstSize + sndSize)),      
      Call("_malloc"),
      Mov(loc, Return())
    )

    // TODO: does the order in which e1 and e2 are evaluated important for efficient register use?
    val (instr1, op1) = codegenExpr(e1, rids.tail)
    val (instr2, op2) = codegenExpr(e2, rids.tail.tail)

    (instrs ++ 
    (instr1 :+ Mov(MemoryBase(loc), op1.asInstanceOf[GenericReg], Some(typeSize(fstSize)))) ++
    (instr2 :+ Mov(MemoryBase(loc, Imm(fstSize)), op2.asInstanceOf[GenericReg], Some(typeSize(sndSize)))), loc)
  }

  /** Given the number of byte, returns the ocrresponding Size.
   * @param s
   *  Number of bytes.
   * @return
   *  corresponding Size.
   */
  private def typeSize(s: Int): Size = s match {
    case 8 => QWORD
    case 4 => DWORD
    case 2 => WORD
    case 1 => BYTE
    case _ => throw new Exception("undefined byte size")
  }

  // /** Generates code for Expr.Fst
  //   * @param e
  //   *  expression
  //   * @param rids
  //   *  A lazy list of register IDs.
  //   * @param ctx
  //   *  The code generation context.
  //   * @return
  //   *  A tuple containing a sequence of instructions and the destination
  //   *  register.
  //   */
  // private def codegenFst(
  //   e: Expr.Expr,
  //   rids: LazyList[Generic]
  // )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) = {
  //   val loc = Generic(rids.head)
  //   val (instr, op) = codegenExpr(e, rids.tail)

  // }

  // TODO: for abinary operation, we should find the min between evaluating the 2 expressions
  // under different order.
  /** Calculates the weight of the given expression.
    * @param expr
    *   The expression to calculate the weight for.
    * @return
    *   The weight of the expression.
    */
  private def weight(expr: Expr.Expr): Int = expr match {
    case Expr.IntLiteral(_)  => 1
    case Expr.BoolLiteral(_) => 1
    case Expr.CharLiteral(_) => 1
    case Expr.StrLiteral(e)  => 0
    case Expr.Len(e)         => throw new Exception("len weight unimplemented")
    case Expr.Ord(e)         => weight(e)
    case Expr.Chr(e)         => weight(e)
    case Expr.Identifier(e)  => 0
    case Expr.PairLiteral(_) =>
      throw new Exception("pairLiteral weight unimplemented")
    case Expr.ArrayElem(_, es) => listWeight(es)
    case Expr.Fst(e)         => throw new Exception("fst weight unimplemented")
    case Expr.Snd(e)         => throw new Exception("snd weight unimplemented")
    case Expr.ArrayLiter(es) => listWeight(es)
    case Expr.NewPair(e1, e2) =>
      throw new Exception("newPair weight unimplemented")
    case Expr.Not(e)            => weight(e)
    case Expr.Neg(e)            => weight(e)
    case Expr.Add(e1, e2)       => binaryWeight(e1, e2)
    case Expr.Sub(e1, e2)       => binaryWeight(e1, e2)
    case Expr.Mul(e1, e2)       => binaryWeight(e1, e2)
    case Expr.Div(e1, e2)       => binaryWeight(e1, e2)
    case Expr.Mod(e1, e2)       => binaryWeight(e1, e2)
    case Expr.Greater(e1, e2)   => binaryWeight(e1, e2)
    case Expr.GreaterEq(e1, e2) => binaryWeight(e1, e2)
    case Expr.Less(e1, e2)      => binaryWeight(e1, e2)
    case Expr.LessEq(e1, e2)    => binaryWeight(e1, e2)
    case Expr.Eq(e1, e2)        => binaryWeight(e1, e2)
    case Expr.Neq(e1, e2)       => binaryWeight(e1, e2)
    case Expr.And(e1, e2)       => binaryWeight(e1, e2)
    case Expr.Or(e1, e2)        => binaryWeight(e1, e2)

    /** for now, has to be from e1 -> en, since thats the order we push the
      * params
      */
    case Expr.Call(_, es) => listWeight(es)

    case _ => throw new Exception("invalid Expression for weight calculation")
  }

  /** Calculates the weight of a binary expression.
    * @param e1
    *   The first expression.
    * @param e2
    *   The second expression.
    * @return
    *   The weight of the binary expression.
    */
  private def binaryWeight(e1: Expr.Expr, e2: Expr.Expr): Int =
    val w1 = weight(e1);
    val w2 = weight(e2);
    max(w1, w2) + (if (w1 == w2) 1 else 0)

  /** Calculates the weight of list of expression.
    * @param es
    *   The list of expressions
    * @return
    *   The weight of the binary expression.
    */
  private def listWeight(es: List[Expr.Expr]): Int =
    var ret = 0
    for (e <- es) {
      ret = max(ret, weight(e))
    }
    // TODO: check that the ret does not need a +1
    ret
}
