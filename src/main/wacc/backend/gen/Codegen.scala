package wacc.backend.gen

import wacc.backend._
import wacc.backend.Instr._
import wacc.backend.Operand._
import wacc.backend.GenericReg._
import wacc.backend.Size._
import wacc.backend.widget._

import wacc.frontend.ast.AST
import wacc.frontend.ast.Stmt
import wacc.frontend.ast.Ident
import wacc.frontend.ast.SymbolTabled
import wacc.frontend.ast.Func
import wacc.frontend.ast.SymbolTable
import wacc.frontend.ast.Type
import wacc.frontend.ast.Type._
import wacc.frontend.ast.Expr
import wacc.frontend.ast.Expr.PairLiteral
import wacc.frontend.ast.Expr.Identifier

type GR = GenericReg

private val paramSize = 8

/** Generates the code for the given AST.
  * @param ast
  *   The abstract syntax tree to generate code for.
  * @param ctx
  *   The code generation context.
  * @return
  *   A sequence of instructions representing the generated code.
  */
def codegenProgram(
    ast: AST
)(using ctx: CodegenCtx): Seq[Instr[GR]] = {
  val funcs = codegenFuncs(ast.funcs)
  val e = ctx.generateLabel()
  val (main, ret) = codegenStmts(ast.stmts.stmts, ast.stmts.table, e)
  (Seq(MainLabel()) ++ codegenSaves(
    ctx.getUsedRegs(ast.stmts.table),
    main,
    e
  ) ++ (if (ret) Seq()
        else Seq(Mov(Return(), Imm(0)))) :+ Ret() :+ Newline()) ++ funcs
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
)(using CodegenCtx): Seq[Instr[GR]] = funcs match {
  case Nil     => Nil
  case f :: fs => codegenFunc(f) ++ Seq(Newline()) ++ codegenFuncs(fs)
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
)(using ctx: CodegenCtx): Seq[Instr[GR]] = {
  val oldVarLocations = ctx.varLocations.clone()
  ctx.insideFunc = true
  ctx.isNested = false

  func.params.take(6).zipWithIndex.map { case (p, index) =>
    ctx.varLocations += (p.ident -> callerSavedGeneric(index))
  }

  func.params.take(6).zipWithIndex.map { case (p, index) =>
    ctx.nestedVarLocations += (p.ident -> MType(
      MemoryBase(Temp11(), Imm(index * 8))
    ))
  }

  val numParams = func.params.size
  ctx.funcParamsNum = numParams

  if (numParams > 6) {
    val overFlowArgs = numParams - 6
    val stackOffset = (overFlowArgs - 1) * 8

    var offset = calleeSavedGeneric.size * 8 + stackOffset
    func.params.takeRight(overFlowArgs).reverse.zipWithIndex.map {
      case (p, index) =>
        ctx.varLocations += (p.ident -> MType(
          MemoryBase(BasePointer(), Imm(offset))
        ))
        offset += 8
    }
  }
  
  val start = ctx.generateLabel()
  val oldFuncLabel = ctx.funcContinueJumpLabel
  ctx.funcContinueJumpLabel = Some(start)

  val last = ctx.generateLabel()
  val (stmts, _) = codegenStmts(func.stmts.stmts, func.stmts.table, last)
  val label = FuncLabel[GR](func.ident.ident)

  ctx.funcContinueJumpLabel = oldFuncLabel

  var regsToPush: Seq[GR] = Seq()

  if (ctx.isNested && numParams <= 6) {
    regsToPush = callerSavedGeneric.take(numParams)
  }

  // Restore old varLocations
  ctx.varLocations = oldVarLocations
  ctx.nestedVarLocations = scala.collection.mutable.Map()
  ctx.insideFunc = false
  ctx.funcParamsNum = 0

  Seq(label) ++ calleeSavedGeneric.map(Push(_)) ++ Seq(
    Mov(BasePointer(), StackPointer())
  ) ++ codegenSaves(
    ctx.getUsedRegs(func.stmts.table),
    (start +: stmts),
    last
  ) ++ Seq(Mov(StackPointer(), BasePointer())) ++ calleeSavedGeneric.reverse
    .map(Pop(_)) :+ Ret()
}

/** Generates a sequence of instructions to save and restore the state of the
  * given registers.
  *
  * This method creates a sequence of instructions that first saves the state of
  * the provided registers (`regs`) onto the stack, then includes the provided
  * inner instructions (`inner`), and finally restores the state of the
  * registers from the stack.
  *
  * @param regs
  *   A sequence of `GR` representing the registers to be saved and restored.
  * @param inner
  *   A sequence of `Instr[GR]` representing the inner instructions to be
  *   executed between the save and restore operations.
  * @param last
  *   The label to jump to when returning from the function.
  * @return
  *   A sequence of `Instr[GR]` representing the complete set of instructions
  *   including saving the registers, executing the inner instructions, and
  *   restoring the registers.
  */
private def codegenSaves(
    regs: Seq[GR],
    inner: Seq[Instr[GR]],
    last: Label[GR]
)(using ctx: CodegenCtx): Seq[Instr[GR]] = {

  val instrs = List.newBuilder[Instr[GR]]
  if (regs.size == 1) {
    instrs += Push(regs.head)
  } else if (regs.size > 1) {
    val size = regs.foldLeft(0)((x, r) => x + r.size.size)
    instrs += Comment("Push used registers")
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
  instrs += Sub(StackPointer(), RSPOffset())
  // Extra label required for CFA optimisation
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
    instrs += Add(StackPointer(), RSPOffset())
  }
  instrs.result :+ last
}

private def codegenFullSaveAndLoadR11(
    regs: Seq[GR],
    inner: Seq[Instr[GR]]
)(using ctx: CodegenCtx): Seq[Instr[GR]] = {
  val allInstrs = if (ctx.insideFunc) {
    codegenSaveToR11(regs) ++ inner ++ loadFromR11Saved(regs)
  } else {
    codegenSaveToR11(callerSavedGeneric.take(6)) ++ inner ++ loadFromR11Saved(
      callerSavedGeneric.take(6)
    )
  }
  allInstrs
}

private def codegenSaveAndLoadAllCallerRegs(
    inner: Seq[Instr[GR]]
)(using ctx: CodegenCtx): Seq[Instr[GR]] = {

  codegenSaveToR11(callerSavedGeneric) ++
    inner ++
    loadFromR11Saved(callerSavedGeneric)

}

private def codegenSaveToR11(
    regs: Seq[GR]
)(using ctx: CodegenCtx): Seq[Instr[GR]] = {

  val instrs = List.newBuilder[Instr[GR]]
  if (regs.size == 1) {
    instrs += Push(regs.head)
  } else if (regs.size > 1) {
    val size = regs.foldLeft(0)((x, r) => x + r.size.size)
    instrs += Comment("Save registers for the caller saved things")
    instrs += Sub(StackPointer(), Imm(size))
    var curr = 0
    for (r <- regs) {
      instrs += Mov(
        MType(MemoryBase(StackPointer(), Imm(curr))),
        r
      )
      curr += r.size.size
    }
  }

  if (ctx.insideFunc) {
    instrs += Comment(
      "Set up R11 as a temporary second base pointer for the caller saved things"
    )
    instrs += Mov(Temp11(), StackPointer(), Some(Size.QWORD))
  }

  instrs.result
}

private def loadFromR11Saved(
    regs: Seq[GR]
)(using ctx: CodegenCtx): Seq[Instr[GR]] = {

  val instrs = List.newBuilder[Instr[GR]]
  instrs += Comment("Pop/peek registers")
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
  *   A tuple containing a sequence of instructions and an optional destination
  *   register.
  */
private def codegenStmts(
    stmts: Seq[Stmt.Stmt[SymbolTabled]],
    st: SymbolTable,
    last: Label[GR],
    stack: Seq[Instr[GR]] = Nil
)(using ctx: CodegenCtx): (Seq[Instr[GR]], Boolean) =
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
      // TODO: This looks like extreme GLORP!!! DEGLORPIFY!!!
      val (instrs, reg) = codegenExpr(rvalue, st)
      if (rvalue.isInstanceOf[Expr.ArrayLiter]) {
        val loc = reg.asInstanceOf[GR]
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
          val (instr, op) = codegenPairElem(e, st, 0, Lea(_, _))
          instr :+ Mov(MemoryBase(op.asInstanceOf[GR]), rReg)
        case Expr.Snd(e) =>
          val (instr, op) = codegenPairElem(e, st, 1, Lea(_, _))
          instr :+ Mov(MemoryBase(op.asInstanceOf[GR]), rReg)
        case _ => throw new Exception("Invalid assignment")
      }
      val (restInstrs, restReg) = codegenStmts(stmts, st, last, stack)
      (rInstrs ++ lInstr ++ restInstrs, restReg)

    case (p: Stmt.Print) :: stmts =>
      val instrs = codegenPrint(p.t, p.e, st)
      val (restInstrs, restReg) = codegenStmts(stmts, st, last, stack)
      (instrs ++ restInstrs, restReg)

    case (p: Stmt.Println) :: stmts =>
      val instrs = codegenPrint(p.t, p.e, st)
      val (restInstrs, restReg) = codegenStmts(stmts, st, last, stack)
      val regsToSave = callerSavedGeneric.take(ctx.funcParamsNum)
      val inside: Seq[Instr[GR]] = Seq(Call(PrintlnWidget()))

      // No need to save and load if we are not inside of a function or in the main scope
      val optionallySaveRegsAndEvalStmts = if (ctx.insideFunc || ctx.insideScope) {
        codegenFullSaveAndLoadR11(regsToSave, inside)
      } else {
        inside
      }

      (
        instrs ++ optionallySaveRegsAndEvalStmts ++ restInstrs,
        restReg
      )

    case (r: Stmt.Read) :: stmts =>
      val (instr, reg) = r.t match {
        case Type.TInt(_) =>
          (Call[GR](ReadiWidget()), Return(DWORD))
        case Type.TChar(_) =>
          (Call[GR](ReadcWidget()), Return(BYTE))
        case _ => throw new Exception("Invalid read type")
      }

      val (loads: Seq[Instr[GR]], save) = r.l match {
        case Expr.Identifier(ident) =>
          val o = ctx.varLocations(ident)
          (Seq(codegenLoadToReg(DestinationIndex(reg.size), o)), Mov(o, reg))

        case Expr.Fst(e @ Expr.Identifier(p)) =>
          st._1(p).ty match {
            case Type.TPair(_, _) =>
              val (instr, op) = codegenPairElem(e, st, 0, Lea(_, _))
              (
                instr :+ codegenLoadToReg(DestinationIndex(reg.size), op),
                Mov(op, reg)
              )
            case _ => throw new Exception("Invalid read location")
          }

        case Expr.Snd(e @ Expr.Identifier(p)) =>
          st._1(p).ty match {
            case Type.TPair(_, _) =>
              val (instr, op) = codegenPairElem(e, st, 1, Lea(_, _))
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
      val instrs = codegenBuiltin(e, ExitWidget(), QWORD, st)
      (instrs, false)

    case Stmt.If(e, stmt1, stmt2) :: stmts =>
      val (instrs, rid) = codegenExpr(e, st)

      // xrid and _ should refer to the same register
      val (xinstrs, xrid) =
        codegenStmts(stmt1.stmts, stmt1.table, last, stack)
      val (yinstrs, _) = codegenStmts(stmt2.stmts, stmt2.table, last, stack)

      val (zinstrs, zrid) = codegenStmts(stmts, st, last, stack)

      val thenBranch: Label[GR] = ctx.generateLabel()
      val elseBranch: Label[GR] = ctx.generateLabel()

      (
        (instrs :+ Cmp(rid, Imm(0)) :+ Je(elseBranch)) ++ (xinstrs :+ Jmp(
          thenBranch
        ) :+ elseBranch) ++ (yinstrs :+ thenBranch) ++ zinstrs,
        zrid
      )
    case Stmt.While(e, stmt) :: stmts =>
      val start: Label[GenericReg] = ctx.generateLabel()
      val end: Label[GenericReg] = ctx.generateLabel()

      val oldJumpLabel = ctx.continueJumpLabel
      ctx.continueJumpLabel = Some(start)

      val (instrs, rid) = codegenExpr(e, st)
      val (xinstrs, xrid) = codegenStmts(stmt.stmts, stmt.table, last, stack)
      val (zinstrs, zrid) = codegenStmts(stmts, st, last, stack)

      ctx.continueJumpLabel = oldJumpLabel

      (
        Seq(start) ++ (instrs :+ Cmp(rid, Imm(0)) :+ Je(
          end
        )) ++ (xinstrs :+ Jmp(start) :+ end) ++ zinstrs,
        zrid
      )
    
    case Stmt.Continue(_) :: _ =>
      ctx.continueJumpLabel match {
        case Some(label) => (Seq(Jmp(label)), false)
        case None        => throw new Exception("Continue outside of loop")
      }
    
    case Stmt.FuncContinue(_) :: _ =>
      ctx.funcContinueJumpLabel match {
        case Some(label) => (Seq(Jmp(label)), false)
        case None        => throw new Exception("FuncContinue outside of function")
      }

    case (x @ Stmt.Begin(stmt)) :: stmts =>
  
      val (saveInstrs, restoreInstrs) = x.redefiner match {
        case Some(v) =>
          (Seq(Push(ctx.varLocations(v))), Seq(Pop(ctx.varLocations(v))))
        case None =>
          (Seq.empty[Instr[GR]], Seq.empty[Instr[GR]])
      }

      // Save varLocations before entering the block
      val oldVarLocations = ctx.varLocations.clone()
      ctx.scopeNested += 1

      val (instrs, xrid) =
        codegenStmts(stmt.stmts, stmt.table, last, stack ++ restoreInstrs)

      ctx.scopeNested -= 1
      ctx.varLocations = oldVarLocations
      val (zinstrs, zrid) = codegenStmts(stmts, st, last, stack)

      (saveInstrs ++ instrs ++ restoreInstrs ++ zinstrs, zrid)

    case Nil => (Seq(), false)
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
    CodegenCtx
): Seq[Instr[GR]] = {

  t match {
    case Type.TInt(_) =>
      codegenBuiltin(e, PrintiWidget(), DWORD, st)
    case Type.TBool(_) =>
      codegenBuiltin(e, PrintbWidget(), BYTE, st)
    case Type.TChar(_) =>
      codegenBuiltin(e, PrintcWidget(), BYTE, st)
    case Type.TString(_) =>
      codegenBuiltin(e, PrintsWidget(), QWORD, st)
    case Type.TArray(t) =>
      t match {
        case TChar(_) =>
          codegenBuiltin(e, PrintsWidget(), QWORD, st)
        case _ =>
          codegenBuiltin(e, PrintpWidget(), QWORD, st)
      }
    case Type.TPair(_, _) =>
      e match {
        case PairLiteral(_) =>
          codegenBuiltin(
            Expr.StrLiteral("(nil)"),
            PrintsWidget(),
            QWORD,
            st
          )
        case _ =>
          codegenBuiltin(e, PrintpWidget(), QWORD, st)
      }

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
    builtin: Widget,
    size: Size,
    st: SymbolTable
)(using
    ctx: CodegenCtx
): Seq[Instr[GR]] =
  e match {
    case Expr.PairLiteral(_) =>
      codegenBuiltin(Expr.StrLiteral("(nil)"), builtin, QWORD, st)
    case _ => {
      val (instrs, reg) = codegenExpr(e, st)
      val regsToSave = callerSavedGeneric.take(ctx.funcParamsNum)
      val inside =
        Seq(codegenLoadToReg(DestinationIndex(size), reg), Call(builtin))

      // No need to save and load if we are not inside of a function or in the main scope
      val optionallySaveRegsAndEvalStmts = if (ctx.insideFunc || ctx.insideScope) {
        codegenFullSaveAndLoadR11(regsToSave, inside)
      } else {
        Seq(Push(Temp8())) ++ inside ++ Seq(Pop(Temp8()))
      }

      instrs ++ optionallySaveRegsAndEvalStmts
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
    dst: Dst[GR],
    src: Dst[GR]
): Instr[GR] =
  src match {
    case x: MemoryOperand[GR] => Lea(dst, x)
    case _                    => Mov(dst, src)
  }

def codegenChr(e: Expr.Expr, st: SymbolTable)(using ctx: CodegenCtx) =
  val (instrs, reg) = codegenExpr(e, st)

  val minCharValue = -128

  (
    instrs ++ List(
      Test(reg.forceSize(BYTE), Imm(minCharValue)),
      CMovNe(SourcePointer(), Return()),
      Jne(ErrBadCharWidget())
    ),
    reg
  )

def codegenArrayElemAddr(
    i: Ident,
    es: List[Expr.Expr],
    rReg: Dst[GR],
    st: SymbolTable
)(using ctx: CodegenCtx): (Seq[Instr[GR]], Dst[GR]) = {
  var instrs: Seq[Instr[GR]] = Seq()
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
            Call(ArrLoadWidget(arrElemSize(t2))) :+
            Mov(ret, Temp9(arrElemSize(t2)))
        } else {
          instrs = instrs ++ intr :+
            Mov(Temp9(), loc) :+
            Mov(Temp10(DWORD), reg) :+
            Mov(Return(QWORD), rReg) :+
            Call(ArrStoreWidget(arrElemSize(t)))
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
)(using ctx: CodegenCtx): (Seq[Instr[GR]], Dst[GR]) =
  expr match {
    case Expr.IntLiteral(i)  => codegenLiteral(i)
    case Expr.BoolLiteral(b) => codegenLiteral(if (b) 1 else 0)
    case Expr.CharLiteral(c) => codegenLiteral(c.toInt)
    case Expr.StrLiteral(s) =>
      val label = ctx.addStringToPool(s)
      val reg = ctx.generateReg()
      (Seq(Lea(reg, MemoryBase(InstructionPointer(), label))), reg)

    case Expr.PairLiteral(_) =>
      val reg = ctx.generateReg()
      (Seq(Mov(reg, Imm(0))), reg)
    case Expr.Identifier(i) =>
      ctx.realRegsInUse += 1
      ctx.varLocations(i) match {
        // TODO for memory loading into regs
        case x: MType[_] =>
          val size = getTypeSize(st._1(i).ty)
          val loc = ctx.generateReg().forceSize(size)
          (Seq(Mov(loc, x.asInstanceOf[MType[GR]], Some(size))), loc)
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

    case Expr.Fst(e)          => codegenPairElem(e, st, 0, Mov(_, _))
    case Expr.Snd(e)          => codegenPairElem(e, st, 1, Mov(_, _))
    case Expr.ArrayLiter(es)  => codegenArrayLiter(es, st)
    case Expr.NewPair(e1, e2) => codegenNewPair(e1, e2, st)

    case Expr.Call(ident, es) =>
      // Push all params onto the heap, using Mov
      ctx.isNested = true
      var offset = 0
      ctx.funcParamsNum = es.size

      /** Collects the types of all parameters in the symbol table.
        * @param table
        *   The symbol table to collect parameter types from.
        * @return
        *   A list of types of all parameters.
        */
      def collectParamTypes(table: SymbolTable): List[Size] = {
        table._2.flatMap { case (_, function) =>
          function.params.map(getTypeSize(_))
        }.toList
      }

      val oldVarLocations = ctx.varLocations.clone()

      if (ctx.insideFunc && ctx.funcParamsNum <= 6) {
        ctx.varLocations = ctx.varLocations ++ ctx.nestedVarLocations
      }

      val paramSizes = collectParamTypes(st)

      val numCallerRegs = 6
      var instrs2: Seq[Instr[GR]] = Seq()
      var stackSetter: Seq[Instr[GR]] = Seq()
      var resetStack: Seq[Instr[GR]] = Seq()

      if (es.size > numCallerRegs) {
        val overFlowArgs = es.size - numCallerRegs

        var offset = overFlowArgs * 8

        stackSetter = stackSetter ++ Seq(
          Mov(BasePointer(), StackPointer()),
          Sub(StackPointer(), Imm(offset))
        )

        resetStack = resetStack ++ Seq(Add(StackPointer(), Imm(offset)))

        offset = offset - 8

        es.takeRight(overFlowArgs).zipWithIndex.map { case (e, index) =>
          val (instr, immReg) = codegenExpr(e, st)
          val movInstr = Mov(
            MType(MemoryBase(StackPointer(), Imm(offset))),
            immReg.forceSize(paramSizes.takeRight(overFlowArgs)(index))
          )
          val extraInstr = Seq(
            movInstr
          )

          offset -= 8
          instrs2 = instrs2 ++ instr ++ extraInstr
        }
      }

      val instrs = es.zipWithIndex.take(6).flatMap { case (e, idx) =>
        val (instr, immReg) = codegenExpr(e, st)
        var reg = immReg
        val extra = reg match {
          case tmp @ MemoryBase(_, _) =>
            reg = ctx.generateReg()
            Seq(Lea(reg, tmp))
          case _ => Seq()
        }
        val res = instr ++ extra :+ Mov(
          callerSavedGeneric(idx),
          reg
        )
        offset += reg.getSize.size
        res
      }

      // Call the function
      val callInstr = Call[GR](ident)

      // Get the return value
      val reg = ctx.generateReg()
      val loadInstr = Mov(reg, Return())
      ctx.varLocations = oldVarLocations
      val regsToSave = callerSavedGeneric.take(ctx.funcParamsNum)
      val inside = (stackSetter ++ instrs ++ instrs2 :+ callInstr)
        ++ resetStack

      // No need to save and load if we are not inside of a function or in the main scope
      val optionallySaveRegsAndEvalStmts = if (ctx.insideFunc || ctx.insideScope) {
        codegenFullSaveAndLoadR11(regsToSave, inside)
      } else {
        inside
      }

      (optionallySaveRegsAndEvalStmts :+ loadInstr, reg)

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
)(using ctx: CodegenCtx): (Seq[Instr[GR]], Dst[GR]) = {
  val reg = ctx.generateReg()
  (List(Mov(reg, Imm(v), Some(DWORD))), reg)
}

/** Generates the code for a character literal.
  * @param c
  *   The character literal.
  * @param ctx
  *   The code generation context.
  * @return
  *   A tuple containing a sequence of instructions and the destination
  *   register.
  */
private def codegenChar(
    c: Char
)(using ctx: CodegenCtx): (Seq[Instr[GR]], Dst[GR]) = {
  val reg = ctx.generateReg()
  (List(Mov(reg, Imm(c.toInt, BYTE), Some(BYTE))), reg)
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
    instr: Dst[GR] => Instr[GR],
    st: SymbolTable
)(using ctx: CodegenCtx): (Seq[Instr[GR]], Dst[GR]) =
  val (instrs, op) = codegenExpr(e, st)
  instr(op) match
    case Neg(_) => {

      (instrs :+ instr(op) :+ Jo(ErrOverflowWidget()), op)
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
    instr: (Dst[GR], Dst[GR]) => Instr[GR],
    st: SymbolTable
)(using ctx: CodegenCtx): (Seq[Instr[GR]], Dst[GR]) =
  val (instrs1, op1) = codegenExpr(e1, st)
  val (instrs2, op2) = codegenExpr(e2, st)
  val extra: Seq[Instr[GR]] = instr(op1, op2) match
    case x: (IMul[GR]) =>
      Seq(IMul(op1, op2, Some(DWORD)), Jo(ErrOverflowWidget()))
    case x: (Add[GR]) =>
      Seq(Add(op1, op2, Some(DWORD)), Jo(ErrOverflowWidget()))
    case x: (Sub[GR]) =>
      Seq(x, Jo(ErrOverflowWidget()))
    case x => Seq(x)
  (instrs1 ++ instrs2 ++ extra, op1)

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
    instr: (Label[GR]) => Instr[GR],
    instr2: Option[(Label[GR]) => Instr[GR]],
    st: SymbolTable
)(using ctx: CodegenCtx): (Seq[Instr[GR]], Dst[GR]) =
  val op = ctx.generateReg()
  val (instr1, op1) = codegenExpr(e1, st)
  val (instr3, op3) = codegenExpr(e2, st)
  val instrs = instr1 ++ instr3 :+ Cmp(op1, op3)

  val end: Label[GR] = ctx.generateLabel()
  val success: Label[GR] = ctx.generateLabel()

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
)(using ctx: CodegenCtx): (Seq[Instr[GR]], Dst[GR]) = {
  val (i1, d1) = codegenExpr(e1, st)
  if (!d1.isInstanceOf[Reg[GR]]) {
    throw new Exception("Cannot divide by memory")
  }

  val (i2, d2) = codegenExpr(e2, st)
  val reg = ctx.generateReg()

  val dst = if (div) Return() else Remainder()

  (
    i1 ++ i2 ++ List(
      Push(Return()), // Save RAX
      Push(Remainder()), // Save RDX
      Cmp(d2, Imm(0)), // Check for division by zero
      Je(ErrDivZeroWidget()),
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
)(using ctx: CodegenCtx): (Seq[Instr[GR]], Dst[GR]) = {
  val loc = ctx.generateReg()
  val elemSize = ctx.arrElemSize

  var instrs: Seq[Instr[GR]] = Seq(
    Comment(s"Allocate memory for ${es.size} element array"),
    Mov(DestinationIndex(), Imm(es.size * elemSize.toBytes + 4)),
    Call(MallocWidget())
  )

  val regsToSave = callerSavedGeneric.take(ctx.funcParamsNum)

  // No need to save and load if we are not inside of a function or in the main scope
  val optionallySaveRegsAndEvalStmts = if (ctx.insideFunc || ctx.insideScope) {
    codegenFullSaveAndLoadR11(regsToSave, instrs)
  } else {
    instrs
  }


  instrs = optionallySaveRegsAndEvalStmts ++ Seq(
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
      // case Expr.IntLiteral(i) =>
      //   Seq(Mov(MType(dst), Imm(i), Some(elemSize)))
      // case Expr.Identifier(i) =>
      //   Seq(Mov(MType(dst), ctx.varLocations(i), Some(elemSize)))
      case _ =>
        val (instr, reg) = codegenExpr(e, st)
        if (reg.isInstanceOf[MemoryOperand[GR]]) {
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
)(using ctx: CodegenCtx): (Seq[Instr[GR]], Dst[GR]) = {
  // val ret = ctx.generateReg()
  // var loc = ret
  // var instrs: Seq[Instr[GR]] = Seq()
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
  var instrs: Seq[Instr[GR]] = Seq()
  var loc = ctx.varLocations(i)
  var ret = ctx.generateReg()
  var t = st._1(i).ty
  for (e <- es) {
    val (intr, reg) = codegenExpr(e, st)
    instrs = instrs ++ intr :+
      Mov(Temp9(), loc) :+
      Mov(Temp10(DWORD), reg) :+
      Call(ArrLoadWidget(arrElemSize(t))) :+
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
)(using ctx: CodegenCtx): (Seq[Instr[GR]], Dst[GR]) =
  e match {
    case Expr.Identifier(ident) =>
      val arr = ctx.varLocations(ident)
      val loc = ctx.generateReg()
      (
        Seq(
          Mov(
            loc,
            MemoryBase(arr.asInstanceOf[GR], Imm(-4))
          )
        ),
        loc
      )
    case Expr.ArrayElem(ident, es) =>
      val (instr, op) = codegenArrayElem(ident, es, st)
      val loc = ctx.generateReg()
      (
        instr :+ Mov(loc, MemoryBase(op.asInstanceOf[GR], Imm(-4))),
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
)(using ctx: CodegenCtx): (Seq[Instr[GR]], Dst[GR]) = {

  val loc = ctx.generateReg()
  val fstSize = ctx.pairElemSizeFst
  val sndSize = ctx.pairElemSizeSnd
  val instrs0: Seq[Instr[GR]] = Seq(
    Comment("Allocate memory for 2 element pair"),
    Mov(DestinationIndex(), Imm(16)),
    Call(MallocWidget())
  )

  val regsToSave = callerSavedGeneric.take(ctx.funcParamsNum)

  // No need to save and load if we are not inside of a function or in the main scope
  val optionallySaveRegsAndEvalStmts = if (ctx.insideFunc || ctx.insideScope) {
    codegenFullSaveAndLoadR11(regsToSave, instrs0)
  } else {
    instrs0
  }

  val instrs = optionallySaveRegsAndEvalStmts :+
    Mov(loc, Return(), Some(QWORD))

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

private def codegenPairElem(
  e: Expr.Expr,
  st: SymbolTable,
  offset: Int,
  instr: (Dst[GR], MemoryBase[GR]) => Instr[GR]
)(using ctx: CodegenCtx): (Seq[Instr[GR]], Dst[GR]) = {
  val (instrs, reg) = codegenExpr(e, st)
  val loc = ctx.generateReg()
  (
  instrs ++ Seq[Instr[GR]](
    Cmp(reg, Imm(0)),
    Je(ErrNullWidget())
  ) :+ instr(
    loc,
    MemoryBase(reg.asInstanceOf[GR], Imm(offset * paramSize))
  ),
  loc
  )
}

private def codegenFree(
    e: Expr.Expr,
    st: SymbolTable
)(using ctx: CodegenCtx): (Seq[Instr[GR]], Dst[GR]) = {
  e match {
    case Expr.Identifier(ident) =>
      val loc = ctx.varLocations(ident)
      st._1(ident).ty match {
        case TPair(_, _) =>
          (
            Seq(Mov(DestinationIndex(), loc), Call(FreePairWidget())),
            loc
          )
        case TArray(_) =>
          (
            Seq(
              Mov(DestinationIndex(), loc),
              Sub(DestinationIndex(), Imm(4)),
              Call(FreeWidget())
            ),
            loc
          )
        case _ => throw new Exception("Invalid free expression")
      }
    case _ => throw new Exception("Invalid free expression")
  }
}