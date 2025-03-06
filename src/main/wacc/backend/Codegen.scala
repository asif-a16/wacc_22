package wacc.backend

import wacc.frontend.ast.AST
import wacc.frontend.ast.Stmt
import wacc.frontend.ast.Expr
import wacc.backend.Instr._
import wacc.backend.Operand._
import wacc.backend.GenericReg._
import wacc.backend.Size._
import wacc.backend.widget._
import wacc.frontend.ast.SymbolTabled
import wacc.frontend.ast.Func
import wacc.backend.RegisterAllocator.allocateRegisters
import wacc.frontend.ast.Type
import wacc.frontend.ast.SymbolTable

import scala.math.max
import wacc.frontend.ast.Type._
import wacc.frontend.ast.Ident
import wacc.frontend.ast.Expr.PairLiteral
import wacc.frontend.ast.Expr.Identifier

val paramSize = 8

object codegen {

  /** Generates the code for the given AST.
    * @param ast
    *   The abstract syntax tree to generate code for.
    * @return
    *   A sequence of instructions representing the generated code.
    */
  def codegen(ast: AST): Seq[Instr[RealReg]] = {
    given CodegenCtx()
    // Remove redundant moves
    val instrs: Seq[Instr[RealReg]] = allocatedProgram(ast)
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
    val funcs = codegenFuncs(ast.funcs)
    val e = ctx.generateLabel()
    val (main, _) = codegenStmts(ast.stmts.stmts, ast.stmts.table, e)
    funcs ++ Seq(MainLabel()) ++ codegenSaves(
      ctx.getUsedRegs(ast.stmts.table),
      main,
      e
    ) :+ Ret()
  }

  /** Generates the code for the given functions.
    * @param funcs
    *   The functions to generate code for.
    * @param ctx
    *   The code generation context.
    * @return
    *   A sequence of instructions representing the generated code for the
    *   functions.
    */
  private def codegenFuncs(
      funcs: Seq[Func[SymbolTabled]]
  )(using CodegenCtx): Seq[Instr[GenericReg]] = funcs match {
    case Nil     => Nil
    case f :: fs => codegenFunc(f) ++ codegenFuncs(fs)
  }

  /** Generates the code for the given function.
    * @param func
    *   The function to generate code for.
    * @param ctx
    *   The code generation context.
    * @return
    *   A sequence of instructions representing the generated code for the
    *   function.
    */
  private def codegenFunc(
      func: Func[SymbolTabled]
  )(using ctx: CodegenCtx): Seq[Instr[GenericReg]] = {
    val oldVarLocations = ctx.varLocations.clone()
    // Get all params from stack

    var offset = 0
    val popParams = func.params.map { p =>
      val loc = ctx.generateReg()
      ctx.varLocations += (p.ident -> loc)
      val res = Mov(loc, MemoryBase(BasePointer(), Imm(offset)))
      offset += paramSize
      res
    }

    val last = ctx.generateLabel()
    val (stmts, reg) = codegenStmts(func.stmts.stmts, func.stmts.table, last)
    val label = FuncLabel[GenericReg](func.ident.ident)

    // Restore old varLocations
    ctx.varLocations = oldVarLocations

    Seq(label) ++ popParams ++ codegenSaves(
      ctx.getUsedRegs(func.stmts.table),
      stmts,
      last
    ) :+ Ret()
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
    * @param last
    *   The label to jump to when returning from the function.
    * @return
    *   A sequence of `Instr[GenericReg]` representing the complete set of
    *   instructions including saving the registers, executing the inner
    *   instructions, and restoring the registers.
    */
  private def codegenSaves(
      regs: Seq[GenericReg],
      inner: Seq[Instr[GenericReg]],
      last: Label[GenericReg]
  ): Seq[Instr[GenericReg]] = {
    val instrs = List.newBuilder[Instr[GenericReg]]
    instrs += Push(BasePointer())
    if (regs.size == 1) {
      instrs += Push(regs.head)
    } else if (regs.size > 1) {
      val size = regs.foldLeft(0)((x, r) => x + r.size.size)
      instrs += Comment(s"push registers")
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
    instrs ++= inner :+ last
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
    * @param last
    *   The label to jump to when returning from the function.
    * @param stack
    *   The stack to pop from when returning from the function.
    * @param ctx
    *   The code generation context.
    * @return
    *   A tuple containing a sequence of instructions and an optional
    *   destination register.
    */
  private def codegenStmts(
      stmts: Seq[Stmt.Stmt[SymbolTabled]],
      st: SymbolTable,
      last: Label[GenericReg],
      stack: Seq[Instr[GenericReg]] = Nil
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Boolean) =
    stmts match {
      case Stmt.Skip :: stmts => codegenStmts(stmts, st, last, stack)

      case Stmt.Declare(t, ident, rvalue) :: stmts =>
        if (t.isInstanceOf[TArray]) {
          ctx.arrElemSize = arrElemSize(t)
        }
        if (t.isInstanceOf[TPair]) {
          ctx.pairElemSizeFst = pairElemFstSize(t)
          ctx.pairElemSizeSnd = pairElemSndSize(t)
        }
        val (instrs, reg) = codegenExpr(rvalue, st)
        if (rvalue.isInstanceOf[Expr.ArrayLiter]) {
          val loc = reg.asInstanceOf[GenericReg]
          val allocInstr = codegenLoadToReg(loc, reg)
          ctx.varLocations += (ident -> loc)
          ctx.arrLocIdent += (MemoryBase(loc) -> ident)
          val (restInstrs, restReg) = codegenStmts(stmts, st, last, stack)
          (instrs ++ Seq(allocInstr) ++ restInstrs, restReg)
        } else {
          val loc = ctx.generateReg()
          val allocInstr = codegenLoadToReg(loc, reg)
          ctx.varLocations += (ident -> loc)
          ctx.arrLocIdent += (MemoryBase(loc) -> ident)
          val (restInstrs, restReg) = codegenStmts(stmts, st, last, stack)
          (instrs ++ Seq(allocInstr) ++ restInstrs, restReg)
        }

      case Stmt.Asgn(l, r) :: stmts =>
        val (rInstrs, rReg) = codegenExpr(r, st)
        val lInstr = l match {

          case Expr.Identifier(ident) =>
            Seq(Mov(ctx.varLocations(ident), rReg))

          case Expr.ArrayElem(ident, es) =>
            val (instr, op) = codegenArrayElemAddr(ident, es, rReg, st)
            instr :+ Mov(op, rReg)
          case Expr.Fst(e) =>
            val (instr, op) = codegenFstAddr(e, st)
            instr :+ Mov(MemoryBase(op.asInstanceOf[GenericReg]), rReg)
          case Expr.Snd(e) =>
            val (instr, op) = codegenSndAddr(e, st)
            instr :+ Mov(MemoryBase(op.asInstanceOf[GenericReg]), rReg)
          case _ => throw new Exception("Invalid assignment")
        }
        val (restInstrs, restReg) = codegenStmts(stmts, st, last, stack)
        (rInstrs ++ lInstr ++ restInstrs, restReg)

      case (p: Stmt.Print) :: stmts =>
        val instrs = codegenPrint(p.t, p.e, st)
        val (restInstrs, restReg) = codegenStmts(stmts, st, last, stack)
        (instrs ++ restInstrs, restReg)

      case (p: Stmt.Println) :: stmts =>
        ctx.addWidget(PrintlnWidget())
        val instrs = codegenPrint(p.t, p.e, st)
        val (restInstrs, restReg) = codegenStmts(stmts, st, last, stack)
        ((instrs :+ Call(BuiltinLabel("println"))) ++ restInstrs, restReg)

      case (r: Stmt.Read) :: stmts =>
        val (instr, reg) = r.t match {
          case Type.TInt(_) =>
            ctx.addWidget(ReadiWidget())
            (Call[GenericReg](BuiltinLabel("readi")), Return(DWORD))
          case Type.TChar(_) =>
            ctx.addWidget(ReadcWidget())
            (Call[GenericReg](BuiltinLabel("readc")), Return(BYTE))
          case _ => throw new Exception("Invalid read type")
        }

        val (loads: Seq[Instr[GenericReg]], save) = r.l match {
          case Expr.Identifier(ident) =>
            val o = ctx.varLocations(ident)
            (Seq(codegenLoadToReg(DestinationIndex(reg.size), o)), Mov(o, reg))

          case Expr.Fst(e @ Expr.Identifier(p)) =>
            st._1(p).ty match {
              case Type.TPair(_, _) =>
                val (instr, op) = codegenFstAddr(e, st)
                (
                  instr :+ codegenLoadToReg(DestinationIndex(reg.size), op),
                  Mov(op, reg)
                )
              case _ => throw new Exception("Invalid read location")
            }

          case Expr.Snd(e @ Expr.Identifier(p)) =>
            st._1(p).ty match {
              case Type.TPair(_, _) =>
                val (instr, op) = codegenSndAddr(e, st)
                (
                  instr :+ codegenLoadToReg(DestinationIndex(reg.size), op),
                  Mov(op, reg)
                )
              case _ => throw new Exception("Invalid read location")
            }
          case _ => throw new Exception("Invalid read location")
        }
        val (restInstrs, restReg) = codegenStmts(stmts, st, last, stack)
        (loads ++ Seq(instr, save) ++ restInstrs, restReg)

      case Stmt.Free(e) :: stmts =>
        val (instrs, reg) = codegenFree(e, st)
        val (restInstrs, restReg) = codegenStmts(stmts, st, last, stack)
        (instrs ++ restInstrs, restReg)

      case Stmt.Return(e) :: _ =>
        val (instrs, rid) = codegenExpr(e, st)
        (
          instrs ++ Seq(Mov(Return(), rid)) ++ stack :+ Jmp(last),
          true
        )
      case Stmt.Exit(e) :: _ =>
        ctx.addWidget(ExitWidget())
        val instrs = codegenBuiltin(e, BuiltinLabel("exit"), QWORD, st)
        (instrs, false)

      case Stmt.If(e, stmt1, stmt2) :: stmts =>
        val (instrs, rid) = codegenExpr(e, st)

        // xrid and _ should refer to the same register
        val (xinstrs, xrid) =
          codegenStmts(stmt1.stmts, stmt1.table, last, stack)
        val (yinstrs, _) = codegenStmts(stmt2.stmts, stmt2.table, last, stack)

        val (zinstrs, zrid) = codegenStmts(stmts, st, last, stack)

        val thenBranch: Label[GenericReg] = ctx.generateLabel()
        val elseBranch: Label[GenericReg] = ctx.generateLabel()

        (
          (instrs :+ Cmp(rid, Imm(0)) :+ Je(elseBranch)) ++ (xinstrs :+ Jmp(
            thenBranch
          ) :+ elseBranch) ++ (yinstrs :+ thenBranch) ++ zinstrs,
          zrid
        )

      /* structure for while:
            expression
            jump to end if expression false
            body
            jump to expression
            end
       */
      case Stmt.While(e, stmt) :: stmts =>
        val (instrs, rid) = codegenExpr(e, st)
        val (xinstrs, xrid) = codegenStmts(stmt.stmts, stmt.table, last, stack)
        val (zinstrs, zrid) = codegenStmts(stmts, st, last, stack)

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
        val (instrs, xrid) =
          codegenStmts(stmt.stmts, stmt.table, last, stack ++ restoreInstrs)
        ctx.varLocations = oldVarLocations
        val (zinstrs, zrid) = codegenStmts(stmts, st, last, stack)

        (saveInstrs ++ instrs ++ restoreInstrs ++ zinstrs, zrid)

      case Nil => (Seq(Mov(Return(), Imm(0))), false)
    }

  /** Generates the code for the given print statement.
    * @param t
    *   The type of the expression to print.
    * @param e
    *   The expression to print.
    * @param ctx
    *   The code generation context.
    * @return
    *   A sequence of instructions representing the print statement.
    */
  def codegenPrint(t: Type.Type, e: Expr.Expr, st: SymbolTable)(using
      ctx: CodegenCtx
  ): Seq[Instr[GenericReg]] = {

    t match {
      case Type.TInt(_) =>
        ctx.addWidget(PrintiWidget())
        codegenBuiltin(e, BuiltinLabel("printi"), DWORD, st)
      case Type.TBool(_) =>
        ctx.addWidget(PrintbWidget())
        codegenBuiltin(e, BuiltinLabel("printb"), BYTE, st)
      case Type.TChar(_) =>
        ctx.addWidget(PrintcWidget())
        codegenBuiltin(e, BuiltinLabel("printc"), BYTE, st)
      case Type.TString(_) =>
        ctx.addWidget(PrintsWidget())
        codegenBuiltin(e, BuiltinLabel("prints"), QWORD, st)
      case Type.TArray(t) =>
        t match {
          case TChar(_) =>
            ctx.addWidget(PrintsWidget())
            codegenBuiltin(e, BuiltinLabel("prints"), QWORD, st)
          case _ =>
            ctx.addWidget(PrintpWidget())
            codegenBuiltin(e, BuiltinLabel("printp"), QWORD, st)
        }
      case Type.TPair(_, _) =>
        e match {
          case PairLiteral(_) =>
            ctx.addWidget(PrintsWidget())
            codegenBuiltin(
              Expr.StrLiteral("(nil)"),
              BuiltinLabel("prints"),
              QWORD,
              st
            )
          case _ =>
            ctx.addWidget(PrintpWidget())
            codegenBuiltin(e, BuiltinLabel("printp"), QWORD, st)
        }

      // case Type.TErasedPair =>

      case x => throw new Exception(s"Invalid print type $x")
    }
  }

  /** Generates the code for the given built-in function call.
    * @param e
    *   The expression to pass as an argument to the built-in function.
    * @param builtin
    *   The name of the built-in function.
    * @param ctx
    *   The code generation context.
    * @return
    *   A sequence of instructions representing the built-in function call.
    */
  def codegenBuiltin(
      e: Expr.Expr,
      builtin: BuiltinLabel[GenericReg],
      size: Size,
      st: SymbolTable
  )(using
      ctx: CodegenCtx
  ): Seq[Instr[GenericReg]] =
    e match {
      case Expr.PairLiteral(_) =>
        codegenBuiltin(Expr.StrLiteral("(nil)"), builtin, QWORD, st)
      case _ => {
        val (instrs, reg) = codegenExpr(e, st)
        instrs :+ codegenLoadToReg(DestinationIndex(size), reg) :+ Call(builtin)
      }
    }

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

  def codegenChr(e: Expr.Expr, st: SymbolTable)(using ctx: CodegenCtx) =
    val (instrs, reg) = codegenExpr(e, st)
    ctx.addWidget(ErrBadCharWidget())

    val minCharValue = -128

    (
      instrs ++ List(
        Test(reg, Imm(minCharValue)),
        CMovNe(SourcePointer(), Return()),
        Jne(BuiltinLabel("errBadChar"))
      ),
      reg
    )

  def codegenArrayElemAddr(
      i: Ident,
      es: List[Expr.Expr],
      rReg: Dst[GenericReg],
      st: SymbolTable
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) = {
    var instrs: Seq[Instr[GenericReg]] = Seq()
    val loc = ctx.varLocations(i)
    val ret = ctx.generateReg()
    var t = st._1(i).ty
    for (e <- es) {
      val (intr, reg) = codegenExpr(e, st)
      t match {
        case TArray(t2) =>
          if (e != es.last) {
            instrs = instrs ++ intr :+
              Mov(Temp9(), loc) :+
              Mov(Temp10(DWORD), reg) :+
              chooseArrLoad(t2) :+
              Mov(ret, Temp9(arrElemSize(t2)))
          } else {
            instrs = instrs ++ intr :+
              Mov(Temp9(), loc) :+
              Mov(Temp10(DWORD), reg) :+
              Mov(Return(QWORD), rReg) :+
              chooseArrStore(t)
          }
        case _ => throw new Exception("Invalid array access")
      }

      t = t match {
        case TArray(t) => t
        case _         => t
      }
    }
    (instrs, ret)
  }

  /** Generates the code for the given expression.
    * @param expr
    *   The expression to generate code for.
    * @param ctx
    *   The code generation context.
    * @return
    *   A tuple containing a sequence of instructions and the destination
    *   register.
    */
  def codegenExpr(
      expr: Expr.Expr,
      st: SymbolTable
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) =
    expr match {
      case Expr.IntLiteral(i)  => codegenLiteral(i)
      case Expr.BoolLiteral(b) => codegenLiteral(if (b) 1 else 0)
      case Expr.CharLiteral(c) => codegenLiteral(c.toInt)
      case Expr.StrLiteral(s) =>
        val label = ctx.addStringToPool(s)
        (Nil, MemoryBase(InstructionPointer(), label))

      case Expr.PairLiteral(_) =>
        val reg = ctx.generateReg()
        (Seq(Mov(reg, Imm(0))), reg)
      case Expr.Identifier(i) =>
        ctx.varLocations(i) match {
          case x: Generic =>
            val loc = ctx.generateReg()
            (Seq(Mov(loc, x)), loc)
          case x => (Nil, x)
        }

      case Expr.ArrayElem(i, es) => codegenArrayElem(i, es, st)

      case Expr.Not(e) => codegenUnary(e, Xor(_, Imm(1)), st)
      case Expr.Neg(e) => codegenUnary(e, Neg(_), st)
      case Expr.Len(e) => codegenLen(e, st)
      case Expr.Ord(e) => codegenExpr(e, st)
      case Expr.Chr(e) => codegenChr(e, st)

      case Expr.Add(e1, e2) => codegenBinary(e1, e2, Add(_, _), st)
      case Expr.Sub(e1, e2) => codegenBinary(e1, e2, Sub(_, _), st)
      case Expr.Mul(e1, e2) => codegenBinary(e1, e2, IMul(_, _), st)

      case Expr.Div(e1, e2)     => codegenDiv(e1, e2, true, st)
      case Expr.Mod(e1, e2)     => codegenDiv(e1, e2, false, st)
      case Expr.Greater(e1, e2) => codegenCompare(e1, e2, Jg(_), None, st)
      case Expr.GreaterEq(e1, e2) =>
        codegenCompare(e1, e2, Jg(_), Some(Je(_)), st)
      case Expr.Less(e1, e2) => codegenCompare(e1, e2, Jl(_), None, st)
      case Expr.LessEq(e1, e2) =>
        codegenCompare(e1, e2, Jl(_), Some(Je(_)), st)
      case Expr.Eq(e1, e2)  => codegenCompare(e1, e2, Je(_), None, st)
      case Expr.Neq(e1, e2) => codegenCompare(e1, e2, Jnz(_), None, st)

      case Expr.And(e1, e2) => codegenBinary(e1, e2, And(_, _), st)
      case Expr.Or(e1, e2)  => codegenBinary(e1, e2, Or(_, _), st)

      case Expr.Fst(e)          => codegenFst(e, st)
      case Expr.Snd(e)          => codegenSnd(e, st)
      case Expr.ArrayLiter(es)  => codegenArrayLiter(es, st)
      case Expr.NewPair(e1, e2) => codegenNewPair(e1, e2, st)

      case Expr.Call(ident, es) =>
        // Push all params onto the heap, using Mov
        var offset = 0
        val instrs = es.flatMap { e =>
          val (instr, immReg) = codegenExpr(e, st)
          var reg = immReg
          val extra = reg match {
            case tmp @ MemoryBase(_, _) =>
              reg = ctx.generateReg()
              Seq(Lea(reg, tmp))
            case _ => Seq()
          }
          val res = instr ++ extra :+ Mov(
            MType(MemoryBase(BasePointer(), Imm(offset))),
            reg
          )
          offset += reg.getSize.size
          res
        }

        // Call the function
        val callInstr = Call[GenericReg](FuncLabel(ident.ident))

        // Get the return value
        val reg = ctx.generateReg()
        val loadInstr = Mov(reg, Return())

        (instrs :+ callInstr :+ loadInstr, reg)
      case _ => throw new Exception("invalid expression for codegen")
    }

  /** Generates the code for a literal value.
    * @param v
    *   The literal value.#
    * @param ctx
    *   The code generation context.
    * @return
    *   A tuple containing a sequence of instructions and the destination
    *   register.
    */
  private def codegenLiteral(
      v: Int
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) = {
    val reg = ctx.generateReg()
    (List(Mov(reg, Imm(v), Some(DWORD))), reg)
  }

  /** Generates the code for a unary expression.
    * @param e
    *   The expression to generate code for.
    * @param instr
    *   The instruction to apply to the expression.
    * @param ctx
    *   The code generation context.
    * @return
    *   A tuple containing a sequence of instructions and the destination
    *   register.
    */
  private def codegenUnary(
      e: Expr.Expr,
      instr: Dst[GenericReg] => Instr[GenericReg],
      st: SymbolTable
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) =
    val (instrs, op) = codegenExpr(e, st)
    instr(op) match
      case Neg(_) => {
        ctx.addWidget(ErrOverflowWidget())
        (instrs :+ instr(op) :+ Jo(BuiltinLabel("errOverflow")), op)
      }
      case _ => (instrs :+ instr(op), op)

  /** Generates the code for a binary expression.
    * @param e1
    *   The first expression.
    * @param e2
    *   The second expression.
    * @param instr
    *   The instruction to apply to the expressions.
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
      st: SymbolTable
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) =
    val (instrs1, op1) = codegenExpr(e1, st)
    val (instrs2, op2) = codegenExpr(e2, st)

    val instrs =
      if (weight(e1) > weight(e2)) instrs1 ++ instrs2 else instrs2 ++ instrs1

    instr(op1, op2) match
      case Sub(_, _) | IMul(_, _) => {
        ctx.addWidget(ErrOverflowWidget())
        (instrs :+ instr(op1, op2) :+ Jo(BuiltinLabel("errOverflow")), op1)
      }
      case Add(_, _) => {
        ctx.addWidget(ErrOverflowWidget())
        e2 match
          case Expr.IntLiteral(i) => {
            (
              instrs1 :+ Add(op1, Imm(i)) :+ Jo(BuiltinLabel("errOverflow")),
              op1
            )
          }
          case _ =>
            (instrs :+ instr(op1, op2) :+ Jo(BuiltinLabel("errOverflow")), op1)
      }
      case _ => {
        (instrs :+ instr(op1, op2), op1)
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
      st: SymbolTable
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) =
    val op = ctx.generateReg()
    val (instr1, op1) = codegenExpr(e1, st)
    val (instr3, op3) = codegenExpr(e2, st)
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
      st: SymbolTable
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) = {
    val (i1, d1) = codegenExpr(e1, st)
    if (!d1.isInstanceOf[Reg[GenericReg]]) {
      throw new Exception("Cannot divide by memory")
    }

    val (i2, d2) = codegenExpr(e2, st)
    val reg = ctx.generateReg()

    val dst = if (div) Return() else Remainder()

    ctx.addWidget(ErrDivZeroWidget())

    (
      i1 ++ i2 ++ List(
        Push(Return()), // Save RAX
        Push(Remainder()), // Save RDX
        Cmp(d2, Imm(0)), // Check for division by zero
        Je(BuiltinLabel("errDivZero")),
        Mov(Return(), d1), // Move low half of dividend into RAX
        Conv(d1),
        IDiv(d2, reg), // Perform the division
        Mov(
          reg,
          dst
        ), // Store quotient or remainder
        Pop(Remainder()), // Restore RDX
        Pop(Return()) // Restore RAX
      ),
      reg
    )
  }

  /** Generates the code for declaring an arrayLiter.
    * @param es
    *   List of array elements.#
    * @param ctx
    *   The code generation context.
    * @return
    *   A tuple containing a sequence of instructions and the destination
    *   register.
    */
  private def codegenArrayLiter(
      es: List[Expr.Expr],
      st: SymbolTable
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) = {
    val loc = ctx.generateReg()
    val elemSize = ctx.arrElemSize
    ctx.addWidget(MallocWidget())
    var instrs: Seq[Instr[GenericReg]] = Seq(
      Comment(s"Allocate memory for ${es.size} element array"),
      Mov(DestinationIndex(), Imm(es.size * elemSize.toBytes + 4)),
      Call(BuiltinLabel("malloc")),
      Mov(loc, Return(), Some(QWORD)),
      Comment(
        "# array pointers are shifted forwards by 4 bytes (to store number of elements in just before actual array)"
      ),
      Add(loc, Imm(4, QWORD)),
      Mov(
        MType(MemoryBase(loc, Imm(-4))),
        Imm(es.size),
        Some(DWORD)
      ) // used to store the size of array
    )
    instrs = instrs ++ es.zipWithIndex.flatMap { case (e, index) =>
      val dst = MType(MemoryBase(loc, Imm(index * elemSize.toBytes)))
      e match {
        case Expr.IntLiteral(i) =>
          Seq(Mov(MType(dst), Imm(i), Some(elemSize)))
        case Expr.Identifier(i) =>
          Seq(Mov(MType(dst), ctx.varLocations(i), Some(elemSize)))
        case _ =>
          val (instr, reg) = codegenExpr(e, st)
          if (reg.isInstanceOf[MemoryOperand[GenericReg]]) {
            // Then we have mem to mem so we should use a tmp reg
            val tmp = ctx.generateReg()
            instr :+ Mov(tmp, reg) :+ Mov(dst, tmp, Some(elemSize))
          } else {
            instr :+ Mov(dst, reg, Some(elemSize))
          }
      }
    }
    (instrs, loc)
  }

  /** Generates the code for declaring an arrayLiter.
    * @param i
    *   Identifier of the array
    * @param es
    *   List of indices.
    * @param ctx
    *   The code generation context.
    * @return
    *   A tuple containing a sequence of instructions and the destination
    *   register.
    */
  private def codegenArrayElem(
      i: Ident,
      es: List[Expr.Expr],
      st: SymbolTable
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) = {
    // val ret = ctx.generateReg()
    // var loc = ret
    // var instrs: Seq[Instr[GenericReg]] = Seq()
    // var arrayAddress = ctx.varLocations(i)
    // var t = st._1(i).ty
    // for (e <- es) {
    //   loc = ctx.generateReg()
    //   e match
    //     case Expr.IntLiteral(i) =>
    //       instrs = instrs :+
    //         Mov(Temp9(QWORD), arrayAddress) :+
    //         Mov(Temp10(DWORD), Imm(i)) :+
    //         chooseArrLoad(t) :+ Mov(ret, Temp9())
    //         arrayAddress = loc
    //         t = t match {
    //           case TArray(t2) => t2
    //           case _          => t
    //         }
    //     case _ =>
    //         val (instr, reg) = codegenExpr(e, st)
    //         instrs = instrs ++ instr :+
    //         Mov(Temp9(QWORD), arrayAddress) :+
    //         Mov(Temp10(DWORD), reg) :+
    //         chooseArrLoad(t) :+ Mov(ret, Tempc9())
    //         arrayAddress = loc
    //         t = t match {
    //           case TArray(t2) => t2
    //           case _          => t
    //         }
    // }
    // (instrs, ret)
    var instrs: Seq[Instr[GenericReg]] = Seq()
    var loc = ctx.varLocations(i)
    var ret = ctx.generateReg()
    var t = st._1(i).ty
    for (e <- es) {
      val (intr, reg) = codegenExpr(e, st)
      instrs = instrs ++ intr :+
        Mov(Temp9(), loc) :+
        Mov(Temp10(DWORD), reg) :+
        chooseArrLoad(t) :+
        Mov(ret, Temp9(arrElemSize(t)))
      t = t match {
        case TArray(t) => t
        case _         => t
      }
      loc = ret
      ret = ctx.generateReg()
    }
    (instrs, loc)
  }

  private def chooseArrLoad(
      t: Type.Type
  )(using ctx: CodegenCtx): Instr[GenericReg] = {
    val size = arrElemSize(t)
    ctx.addWidget(ArrLoadWidget(size))
    size match {
      case BYTE =>
        Call(BuiltinLabel("arrLoad1"))
      case DWORD =>
        Call(BuiltinLabel("arrLoad4"))
      case QWORD =>
        Call(BuiltinLabel("arrLoad8"))
      case _ => throw new Exception("invalid type")
    }
  }

  private def chooseArrStore(
      t: Type.Type
  )(using ctx: CodegenCtx): Instr[GenericReg] = {
    val size = arrElemSize(t)
    ctx.addWidget(ArrStoreWidget(size))
    size match {
      case BYTE =>
        Call(BuiltinLabel("arrStore1"))
      case DWORD =>
        Call(BuiltinLabel("arrStore4"))
      case QWORD =>
        Call(BuiltinLabel("arrStore8"))
      case _ => throw new Exception("invalid type")
    }
  }

  /** Generates the code for usage of len
    * @param e
    *   The array identifier.
    * @param ctx
    *   The code generation context.
    * @return
    *   A tuple containing a sequence of instructions and the destination
    *   register.
    */
  private def codegenLen(
      e: Expr.Expr,
      st: SymbolTable
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) =
    e match {
      case Expr.Identifier(ident) =>
        val arr = ctx.varLocations(ident)
        val loc = ctx.generateReg()
        (
          Seq(
            Mov(
              loc,
              MemoryBase(arr.asInstanceOf[GenericReg], Imm(-4))
            )
          ),
          loc
        )
      case Expr.ArrayElem(ident, es) =>
        val (instr, op) = codegenArrayElem(ident, es, st)
        val loc = ctx.generateReg()
        (
          instr :+ Mov(loc, MemoryBase(op.asInstanceOf[GenericReg], Imm(-4))),
          loc
        )
      case _ => throw new Exception("expression after Len should be Identifier")
    }

  /** Returns the size of the given type.
    * @param t
    *   The type to get the size for.
    * @return
    *   The size of the type.
    */
  private def getTypeSize(t: Type.Type): Size = t match {
    case Type.TInt(_)     => DWORD
    case Type.TBool(_)    => BYTE
    case Type.TChar(_)    => BYTE
    case Type.TString(_)  => QWORD
    case Type.TArray(_)   => QWORD
    case Type.TPair(_, _) => QWORD
    case Type.TErasedPair => QWORD
    case _                => throw new Exception(s"invalid type $t")
  }

  /** Generates the code for the given expression.
    * @param expr
    *   The expression to generate code for.
    * @param ctx
    *   The code generation context.
    * @return
    *   A tuple containing a sequence of instructions and the destination
    *   register.
    */
  private def arrElemSize(t: Type.Type): Size = t match {
    case TArray(t2) => getTypeSize(t2)
    case _          => throw new Exception("should be type array")
  }

  /** Returns the size of the first element of the given pair type.
    * @param t
    *   The pair type to get the size for.
    * @return
    *   The size of the first element of the pair.
    */
  private def pairElemFstSize(t: Type.Type): Size = t match {
    case TPair(fst, _) => getTypeSize(fst)
    case _             => throw new Exception("should be type pair")
  }

  /** Returns the size of the second element of the given pair type.
    * @param t
    *   The pair type to get the size for.
    * @return
    *   The size of the second element of the pair.
    */
  private def pairElemSndSize(t: Type.Type): Size = t match {
    case TPair(_, snd) => getTypeSize(snd)
    case _             => throw new Exception("should be type pair")
  }

  private def codegenNewPair(
      e1: Expr.Expr,
      e2: Expr.Expr,
      st: SymbolTable
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) = {
    ctx.addWidget(MallocWidget())
    val loc = ctx.generateReg()
    val fstSize = ctx.pairElemSizeFst
    val sndSize = ctx.pairElemSizeSnd
    val instrs: Seq[Instr[GenericReg]] = Seq(
      Comment("Allocate memory for 2 element pair"),
      Mov(DestinationIndex(), Imm(16)),
      Call(BuiltinLabel("malloc")),
      Mov(loc, Return(), Some(QWORD))
    )

    val (instr1, reg1) = codegenExpr(e1, st)
    val (instr2, reg2) = codegenExpr(e2, st)
    (
      instrs ++
        (instr1 :+ Mov(MType(MemoryBase(loc, Imm(0))), reg1, Some(fstSize))) ++
        (instr2 :+ Mov(
          MType(MemoryBase(loc, Imm(paramSize))),
          reg2,
          Some(sndSize)
        )),
      loc
    )
  }

  private def codegenFst(
      e: Expr.Expr,
      st: SymbolTable
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) = {
    ctx.addWidget(ErrNullWidget())
    val (instr, reg) = codegenExpr(e, st)
    val loc = ctx.generateReg()
    (
      instr ++ Seq[Instr[GenericReg]](
        Cmp(reg, Imm(0)),
        Je(BuiltinLabel("errNull"))
      ) :+ Mov(
        loc,
        MemoryBase(reg.asInstanceOf[GenericReg], Imm(0))
      ),
      loc
    )
  }

  private def codegenFstAddr(
      e: Expr.Expr,
      st: SymbolTable
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) = {
    ctx.addWidget(ErrNullWidget())
    val (instr, reg) = codegenExpr(e, st)
    val loc = ctx.generateReg()
    (
      instr ++ Seq[Instr[GenericReg]](
        Cmp(reg, Imm(0)),
        Je(BuiltinLabel("errNull"))
      ) :+ Lea(
        loc,
        MemoryBase(reg.asInstanceOf[GenericReg], Imm(0))
      ),
      loc
    )
  }

  private def codegenSnd(
      e: Expr.Expr,
      st: SymbolTable
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) = {
    ctx.addWidget(ErrNullWidget())
    val (instr, reg) = codegenExpr(e, st)
    val loc = ctx.generateReg()
    (
      instr ++ Seq[Instr[GenericReg]](
        Cmp(reg, Imm(0)),
        Je(BuiltinLabel("errNull"))
      ) :+ Mov(loc, MemoryBase(reg.asInstanceOf[GenericReg], Imm(paramSize))),
      loc
    )
  }

  private def codegenSndAddr(
      e: Expr.Expr,
      st: SymbolTable
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) = {
    ctx.addWidget(ErrNullWidget())
    val (instr, reg) = codegenExpr(e, st)
    val loc = ctx.generateReg()
    (
      instr ++ Seq[Instr[GenericReg]](
        Cmp(reg, Imm(0)),
        Je(BuiltinLabel("errNull"))
      ) :+ Lea(loc, MemoryBase(reg.asInstanceOf[GenericReg], Imm(paramSize))),
      loc
    )
  }

  private def codegenFree(
      e: Expr.Expr,
      st: SymbolTable
  )(using ctx: CodegenCtx): (Seq[Instr[GenericReg]], Dst[GenericReg]) = {
    e match {
      case Expr.Identifier(ident) =>
        val loc = ctx.varLocations(ident)
        st._1(ident).ty match {
          case TPair(_, _) =>
            ctx.addWidget(FreePairWidget())
            (
              Seq(Mov(DestinationIndex(), loc), Call(BuiltinLabel("freepair"))),
              loc
            )
          case TArray(_) =>
            ctx.addWidget(FreeWidget())
            (
              Seq(
                Mov(DestinationIndex(), loc),
                Sub(DestinationIndex(), Imm(4)),
                Call(BuiltinLabel("free"))
              ),
              loc
            )
          case _ => throw new Exception("Invalid free expression")
        }
      case _ => throw new Exception("Invalid free expression")
    }
  }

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
    ret
}
