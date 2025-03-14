package wacc.decompiler.backend.aet

import wacc.decompiler.backend.cfa._
import wacc.decompiler.frontend._
import wacc.util.OptUnit

import scala.collection.mutable
import scala.util.matching.Regex
import wacc.decompiler.backend.map.Type
import wacc.decompiler.backend.aet.AET.Add

/** Represents a register file used in the decompiler backend.
  * @param consts
  *   A set of constant strings.
  */
class RegisterFile(val consts: Set[String]) {
  val parentState = mutable.Map[String, AETExpr]()
  val state = mutable.Map[String, AETExpr]()
  var stateHistory = mutable.Seq[(String, AETExpr)]()
  var pushStack: Int = 0
  val cmpUnit = OptUnit[(AETExpr, AETExpr)]()
  var jumpCond: AETExpr = AET.Imm(0)
  val arrayRegisters = mutable.Set[String]()
  val callStack = mutable.Stack[(String, AETExpr)]()

  var tmpCounter = 0

  /** Creates a copy of the current RegisterFile.
    * @return
    *   A new RegisterFile instance.
    */
  def copy(deep: Boolean = true): RegisterFile = {
    val newRF = RegisterFile(consts)

    if (deep) {
      state.foreach { case (k, v) => newRF.parentState(k) = v }
      parentState.foreach { case (k, v) => newRF.parentState(k) = v }
      arrayRegisters.foreach(newRF.arrayRegisters.add)
    }

    newRF.pushStack = pushStack
    newRF.inLoop = inLoop
    newRF.tmpCounter = tmpCounter
    newRF
  }

  /** Creates assignments from the current state.
    * @return
    *   A tuple containing a sequence of AETInstrs.
    */
  def createAsgns(): Seq[AETInstr] = {
    (this.stateHistory.toSeq ++ this.arrayRegisters.map(x => (x, read(x))))
      .collect { case (reg, expr) =>
        AET.Asgn(AET.Var(reg), expr)
      }
      .filter {
        case AET.Asgn(AET.Var(n), _) if consts.contains(n) => false
        case AET.Asgn(AET.Var(n), AET.Var(v)) if n == v    => false
        case _                                             => true
      }
  }

  /** Merges the state from another RegisterFile.
    * @param newstate
    *   The new RegisterFile state.
    */
  def mergeFrom(newstate: RegisterFile): Unit = {
    newstate.state.foreach { case (reg, expr) =>
      parentState(reg) = expr
    }
    newstate.arrayRegisters.foreach(arrayRegisters.add)
    this.tmpCounter = newstate.tmpCounter
    this.jumpCond = newstate.jumpCond
    this.pushStack = newstate.pushStack
  }

  /** A flag indicating whether the current context is within a loop.
    */
  var inLoop = false

  /** Marks the beginning of a loop context by setting the `inLoop` flag to
    * true.
    */
  def startLoop(): Unit =
    inLoop = true

  /** Marks the end of a loop context by setting the `inLoop` flag to false.
    */
  def endLoop(): Unit =
    inLoop = false

  /** Writes an expression to a register.
    * @param reg
    *   The register name.
    * @param expr
    *   The expression to write.
    */
  def write(reg: String, expr: AETExpr): Unit = {
    var e = expr
    if (getAllRegs(e).contains(reg)) {
      e = replaceInExpr(e, reg, read(reg))
    }
    e = simplifyExpr(e)
    state(reg) = e
    // println(s"$expr has ${!getAllRegs(expr).contains(reg)}")
    if (!arrayRegisters.contains(reg) || getAllRegs(expr).contains(reg))
      stateHistory :+= (reg, e)
    e match {
      case AET.Sub(AET.Array(_), _) => arrayRegisters.add(reg)
      case AET.Array(_)             => arrayRegisters.add(reg)
      case AET.Var(v) =>
        arrayRegisters.remove(v)
      // arrayRegisters.add(reg)
      case AET.ArrAccess(AET.Var(v), _) =>
        arrayRegisters.remove(v)
      // arrayRegisters.add(reg)
      case _ => ()
    }
  }

  /** Reads an expression from a register.
    * @param reg
    *   The register name.
    * @return
    *   The expression read from the register.
    */
  def read(reg: String): AETExpr = {
    if (inLoop) {
      return AET.Var(reg)
    }
    state.getOrElse(
      reg,
      parentState.getOrElse(reg, AET.Var(reg))
    )
  }

  def isArrayCons(reg: String): Boolean = read(reg) match {
    case AET.Sub(AET.Array(_), AET.Imm(0)) => true
    case _                                 => false
  }

  def setArrayCons(reg: String, size: Int, value: AETExpr): AETExpr = read(
    reg
  ) match {
    case AET.Sub(AET.Array(xs), AET.Imm(x)) =>
      AET.Sub(AET.Array(xs :+ value), AET.Imm(x))
    case x => x
  }

  /** Gets an AETExpr from a DeOperand.
    * @param op
    *   The DeOperand.
    * @return
    *   The corresponding AETExpr.
    */
  def get(op: DeOperand): AETExpr = op match {
    case DeImm(imm) => AET.Imm(imm)
    case r: DeDst   => read(r.repr)
  }

  /** Gets a load effective address (LEA) expression from a DeOperand.
    * @param op
    *   The DeOperand.
    * @return
    *   The corresponding AETExpr.
    */
  def lea(op: DeOperand): AETExpr = op match {
    case DeMemLabel(DeReg("rip"), x) if consts.contains(x) => AET.Const(x)
    case r: DeDst                                          => AET.Var(r.repr)
    case DeImm(i)                                          => AET.Imm(i)
  }

  /** Dumps the final register state to the console.
    */
  def dump(): Unit = {
    (state ++ parentState).foreach { case (reg, expr) =>
      println(s"$reg = ${expr}")
    }
  }

  /** Updates the jump condition using a comparison unit.
    * @param cons
    *   The comparison function.
    * @param default
    *   The default value if the comparison unit is empty.
    */
  def cmpUnitOr(
      cons: (AETExpr, AETExpr) => AETExpr,
      default: Boolean
  ) = {
    if (cmpUnit.exists) {
      val (lhs, rhs) = cmpUnit.peek()
      jumpCond = cons(lhs, rhs)
    } else {
      jumpCond = AET.Imm(0)
    }
  }
}

/** A map of built-in functions with their corresponding AETInstr generators.
  */
val builtins: Map[Regex, ((String, RegisterFile) => Option[AETInstr])] = Map(
  "_exit".r -> ((_, _) => Some(AET.Exit(AET.Var("rdi")))),
  "_read[ic]".r -> ((s, r) => {
    val t = if (s.endsWith("i")) Type.TInt else Type.TChar
    val v = s"tmp_${r.tmpCounter}"
    r.tmpCounter += 1
    r.write("rax", AET.Var(v))
    Some(AET.Read(t, AET.Var(v), AET.Var("rdi")))
  }),
  "_print[ibspc]".r -> ((s, r) =>
    val t = s.last match {
      case 'i' => Type.TInt
      case 'b' => Type.TBool
      case 's' => Type.TString
      case 'c' => Type.TChar
      case 'p' => Type.TArray(Type.TMalleable)
    }
    val v = s"tmp_${r.tmpCounter}"
    r.tmpCounter += 1
    r.write(v, r.read("rdi"))
    Some(AET.Print(t, AET.Var(v)))
  ),
  "_println".r -> ((_, _) => Some(AET.Println())),
  "_malloc".r -> ((_, r) => {
    r.write("rax", AET.Sub(AET.Array(Nil), AET.Imm(4)))
    None
  }),
  "_free".r -> ((_, r) => {
    // TODO: Free
    None
  }),
  "_arrLoad[1248]".r -> ((s, r) => {
    r.write("r9", AET.ArrAccess(AET.Var("r9"), r.read("r10")))
    None
  }),
  "_arrStore[1248]".r -> ((s, r) => {
    Some(AET.Asgn(AET.ArrAccess(AET.Var("r9"), r.read("r10")), r.read("rax")))
  })
)

/** Object containing methods to convert CFA to AET.
  */
object Converter {

  /** Processes a CFA function and converts it to a sequence of AET
    * instructions.
    * @param func
    *   The CFA function.
    * @param A
    *   sequence of function parameters.
    * @param consts
    *   A set of constant strings.
    * @param Whether
    *   the function is the main function.
    * @return
    *   A sequence of AET instructions.
    */
  def processFunction(
      func: CFAFunction,
      params: Seq[(String, Type)],
      consts: Set[String],
      isMain: Boolean
  ): Seq[AETInstr] = {
    if (builtins.keySet.exists(_.matches(func.name))) {
      return Nil
    }
    val state = RegisterFile(consts)
    val pre = params.map { case (n, t) => AET.Declare(t, AET.Var(n)) }
    val res = pre ++ func.blocks.flatMap(processBlock(_, state))
    if (isMain) {
      res
    } else {
      res :+ AET.Return(AET.Var("rax"))
    }
  }

  /** Processes a CFA block and converts it to a sequence of AET instructions.
    * @param block
    *   The CFA block.
    * @param state
    *   The current RegisterFile state.
    * @return
    *   A sequence of AET instructions.
    */
  def processBlock(
      block: CFABlock,
      state: RegisterFile
  ): Seq[AETInstr] = {
    block match {
      case CFAInstrs(instrs) =>
        val builder = mutable.ListBuffer[AETInstr]()
        val newstate = state.copy()
        instrs.foreach(processInstr(_, newstate, builder))
        val res = builder.result()

        state.mergeFrom(newstate)
        newstate.createAsgns() ++ res

      case CFAIfElse(conditionBlock, ifBlocks, elseBlocks) =>
        val builder = mutable.ListBuffer[AETInstr]()
        conditionBlock.instrs.foreach(processInstr(_, state, builder))

        val c = state.jumpCond
        val rs = getAllRegs(c)
        val ifState = state.copy()
        val elseState = state.copy()
        val i2 = ifBlocks.flatMap(processBlock(_, ifState))
        val i3 = elseBlocks.flatMap(processBlock(_, elseState))

        val original = state.state ++ state.parentState
        val ifDiff = (ifState.state.toMap ++ ifState.parentState.toMap).filter {
          case (k, v) => original.get(k) != Some(v)
        }
        val elseDiff =
          (elseState.state.toMap ++ elseState.parentState.toMap).filter {
            case (k, v) => original.get(k) != Some(v)
          }
        val asgns = state.createAsgns().collect {
          case x @ AET.Asgn(AET.Var(n), _) if rs.contains(n) => x
        }

        ifDiff.foreach { case (k, _) =>
          state.state.remove(k); state.parentState.remove(k)
        }
        elseDiff.foreach { case (k, _) =>
          state.state.remove(k); state.parentState.remove(k)
        }

        asgns ++ builder.result() ++ Seq(AET.IfElse(c, i2, i3))

      case CFALoop(conditionBlock, bodyBlocks) =>
        val state2 = state.copy(deep = false)
        val builder = mutable.ListBuffer[AETInstr]()
        processAsCondition(builder, state2, conditionBlock)
        val c = AET.Not(state2.jumpCond)

        val bodyState = state.copy(deep = false)
        bodyState.startLoop()
        val i2 = bodyBlocks.flatMap(processBlock(_, bodyState))
        bodyState.endLoop()

        val original = state.state ++ state.parentState
        val bodyDiff =
          (bodyState.state.toMap ++ bodyState.parentState.toMap).filter {
            case (k, v) => original.get(k) != Some(v)
          }

        val asgns = state2.createAsgns().collect {
          case x @ AET.Asgn(AET.Var(n), _) if getAllRegs(c).contains(n) => x
        }

        bodyDiff.foreach { case (k, _) =>
          state.state.remove(k); state.parentState.remove(k)
        }

        asgns ++ builder.result() ++ Seq(AET.While(c, i2))
    }
  }

  def processAsCondition(
      builder: mutable.ListBuffer[AETInstr],
      state: RegisterFile,
      blocks: Seq[CFABlock]
  ) = {
    blocks.foreach {
      case CFAInstrs(instrs) =>
        instrs.foreach(processInstr(_, state, builder, false))
      case CFAIfElse(conditionBlock, ifBlocks, elseBlocks) =>
        throw new RuntimeException("huh")
      case CFALoop(conditionBlock, bodyBlocks) =>
        throw new RuntimeException("what the fuck????")
    }
    state.jumpCond
  }

  /** Processes a single CFA instruction and updates the RegisterFile state.
    * @param instr
    *   The CFA instruction.
    * @param regs
    *   The current RegisterFile state.
    * @param nodes
    *   A buffer to collect AET instructions.
    * @param resetCmp
    *   Whether to reset the cmp on encounter
    */
  def processInstr(
      instr: DeInstr,
      regs: RegisterFile,
      nodes: mutable.ListBuffer[AETInstr],
      resetCmp: Boolean = true
  ) =
    // Perform generation
    instr match {
      case DeMov(DeMem1(DeReg(id), _), s) if regs.isArrayCons(id) =>
        regs.write(id, regs.setArrayCons(id, 8, regs.get(s)))
      case DeMov(d, s) => regs.write(d.repr, regs.get(s))
      case DeLea(d, s) => regs.write(d.repr, regs.lea(s))

      case DeAdd(d, s)  => regs.write(d.repr, AET.Add(regs.get(d), regs.get(s)))
      case DeSub(d, s)  => regs.write(d.repr, AET.Sub(regs.get(d), regs.get(s)))
      case DeIMul(d, s) => regs.write(d.repr, AET.Mul(regs.get(d), regs.get(s)))

      // Divides register rax by the source operand and stores the result in rax
      case DeIDiv(src) =>
        val prevRax = regs.read("rax")
        val divisor = regs.get(src)
        // Store the division expression
        regs.write("rax", AET.Div(prevRax, divisor))
        regs.write("rdx", AET.Mod(prevRax, divisor))

      case DeAnd(d, s) => regs.write(d.repr, AET.And(regs.get(d), regs.get(s)))
      case DeOr(d, s)  => regs.write(d.repr, AET.Or(regs.get(d), regs.get(s)))
      case DeXor(d, s) => regs.write(d.repr, AET.Xor(regs.get(d), regs.get(s)))

      case DeNeg(d) => regs.write(d.repr, AET.Neg(regs.get(d)))
      case DeNot(d) => regs.write(d.repr, AET.Not(regs.get(d)))

      case DeCmp(s1, s2) =>
        // if (resetCmp)
        //   regs.jumpCond = AET.Imm(0)
        regs.cmpUnit.push((regs.get(s1), regs.get(s2)))

      case DePush(s) =>
        regs.write(s"stack_${regs.pushStack}", regs.get(s))
        regs.pushStack += 1
      case DePop(d) if (regs.pushStack > 0) =>
        regs.pushStack -= 1
        regs.write(d.repr, AET.Var(s"stack_${regs.pushStack}"))

      case DeJmp(_) =>
      // regs.jumpCond = AET.Imm(1)

      case DeJe(_) =>
        regs.cmpUnitOr(AET.Eq(_, _), false)

      case DeJne(_) =>
        regs.cmpUnitOr(AET.Neq(_, _), false)

      case DeJg(_) =>
        regs.cmpUnitOr(AET.Gt(_, _), false)

      case DeJge(_) =>
        regs.cmpUnitOr(AET.Gte(_, _), false)

      case DeJl(_) =>
        regs.cmpUnitOr(AET.Lt(_, _), false)

      case DeJle(_) =>
        regs.cmpUnitOr(AET.Lte(_, _), false)

      case DeSete(d) =>
        regs.cmpUnitOr(AET.Eq(_, _), false)
        regs.state.put(d.repr, regs.jumpCond)

      case DeSetne(d) =>
        regs.cmpUnitOr(AET.Neq(_, _), false)
        regs.state.put(d.repr, regs.jumpCond)

      case DeSetg(d) =>
        regs.cmpUnitOr(AET.Gt(_, _), false)
        regs.state.put(d.repr, regs.jumpCond)

      case DeSetge(d) =>
        regs.cmpUnitOr(AET.Gte(_, _), false)
        regs.state.put(d.repr, regs.jumpCond)

      case DeSetl(d) =>
        regs.cmpUnitOr(AET.Lt(_, _), false)
        regs.state.put(d.repr, regs.jumpCond)

      case DeSetle(d) =>
        regs.cmpUnitOr(AET.Lte(_, _), false)
        regs.state.put(d.repr, regs.jumpCond)

      case DeCall(label) =>
        val matches = builtins.keySet.filter(_.matches(label))
        if (matches.size > 1) {
          println(s"[WARNING] Multiple matches for $label: $matches")
        } else if (matches.isEmpty) {
          regs.write("rax", AET.Var(s"call_$label"))
          nodes += AET.Call(
            AET.Var(s"call_$label"),
            label,
            regs.callStack.toSeq.reverse.map(x => (x._1, regs.read(x._1)))
          )
        } else {
          builtins(matches.head)(label, regs) match {
            case Some(instr) => nodes += instr
            case None        => ()
          }
        }

      case x: DeIgnore => ()

      case x => println(s"Unimplemented: $x")
    }

    // Update call stack
    instr match {
      case DeMov(d, s) =>
        d match {
          case DeMem1(DeReg("rsp"), _) => ()
          case _ =>
            s match {
              case _: DeImm => regs.callStack.push((d.repr, regs.get(s)))
              case x: DeDst =>
                if (
                  !regs.callStack.isEmpty && regs.callStack.top._1 == x.repr
                ) {
                  regs.callStack.pop()
                }
                regs.callStack.push((d.repr, regs.get(s)))
            }
        }
      case DeLea(d, s) =>
        regs.callStack.push((d.repr, regs.get(s)))

      case _ => regs.callStack.clear()
    }
}

def getAllRegs(expr: AETExpr): Seq[String] = expr match {
  case AET.Var(id)         => Seq(id)
  case AET.ArrAccess(v, e) => getAllRegs(e)
  case AET.Array(s)        => s.flatMap(getAllRegs)
  case e: UnaryAETExpr     => getAllRegs(e.expr)
  case e: BinaryAETExpr    => getAllRegs(e.lhs) ++ getAllRegs(e.rhs)
  case _                   => Nil
}

def replaceInExpr(expr: AETExpr, v: String, n: AETExpr): AETExpr = expr match {
  case AET.Var(id) if id == v => n
  case AET.ArrAccess(x, e) =>
    AET.ArrAccess(replaceInExpr(x, v, n), replaceInExpr(e, v, n))
  case AET.Array(s) => AET.Array(s.map(replaceInExpr(_, v, n)))
  case AET.Add(lhs, rhs) =>
    AET.Add(replaceInExpr(lhs, v, n), replaceInExpr(rhs, v, n))
  case AET.Sub(lhs, rhs) =>
    AET.Sub(replaceInExpr(lhs, v, n), replaceInExpr(rhs, v, n))
  case AET.Mul(lhs, rhs) =>
    AET.Mul(replaceInExpr(lhs, v, n), replaceInExpr(rhs, v, n))
  case AET.Div(lhs, rhs) =>
    AET.Div(replaceInExpr(lhs, v, n), replaceInExpr(rhs, v, n))
  case AET.Mod(lhs, rhs) =>
    AET.Mod(replaceInExpr(lhs, v, n), replaceInExpr(rhs, v, n))
  case AET.Neg(expr) => AET.Neg(replaceInExpr(expr, v, n))
  case AET.Not(expr) => AET.Not(replaceInExpr(expr, v, n))
  case AET.Eq(lhs, rhs) =>
    AET.Eq(replaceInExpr(lhs, v, n), replaceInExpr(rhs, v, n))
  case AET.Neq(lhs, rhs) =>
    AET.Neq(replaceInExpr(lhs, v, n), replaceInExpr(rhs, v, n))
  case AET.Gt(lhs, rhs) =>
    AET.Gt(replaceInExpr(lhs, v, n), replaceInExpr(rhs, v, n))
  case AET.Gte(lhs, rhs) =>
    AET.Gte(replaceInExpr(lhs, v, n), replaceInExpr(rhs, v, n))
  case AET.Lt(lhs, rhs) =>
    AET.Lt(replaceInExpr(lhs, v, n), replaceInExpr(rhs, v, n))
  case AET.Lte(lhs, rhs) =>
    AET.Lte(replaceInExpr(lhs, v, n), replaceInExpr(rhs, v, n))
  case AET.And(lhs, rhs) =>
    AET.And(replaceInExpr(lhs, v, n), replaceInExpr(rhs, v, n))
  case AET.Or(lhs, rhs) =>
    AET.Or(replaceInExpr(lhs, v, n), replaceInExpr(rhs, v, n))
  case AET.Xor(lhs, rhs) =>
    AET.Xor(replaceInExpr(lhs, v, n), replaceInExpr(rhs, v, n))
  case e => e
}

def simplifyExpr(expr: AETExpr): AETExpr = expr match {
  case AET.Add(AET.Imm(x), AET.Imm(y)) => AET.Imm(x + y)
  case AET.Sub(AET.Imm(x), AET.Imm(y)) => AET.Imm(x - y)
  case AET.Mul(AET.Imm(x), AET.Imm(y)) => AET.Imm(x * y)
  case AET.Div(AET.Imm(x), AET.Imm(y)) => AET.Imm(x / y)
  case AET.Mod(AET.Imm(x), AET.Imm(y)) => AET.Imm(x % y)
  case AET.Neg(AET.Imm(x))             => AET.Imm(-x)
  case AET.Not(AET.Imm(x))             => AET.Imm(if x == 0 then 1 else 0)
  case AET.Eq(AET.Imm(x), AET.Imm(y))  => AET.Imm(if x == y then 1 else 0)
  case AET.Neq(AET.Imm(x), AET.Imm(y)) => AET.Imm(if x != y then 1 else 0)
  case AET.Gt(AET.Imm(x), AET.Imm(y))  => AET.Imm(if x > y then 1 else 0)
  case AET.Gte(AET.Imm(x), AET.Imm(y)) => AET.Imm(if x >= y then 1 else 0)
  case AET.Lt(AET.Imm(x), AET.Imm(y))  => AET.Imm(if x < y then 1 else 0)
  case AET.Lte(AET.Imm(x), AET.Imm(y)) => AET.Imm(if x <= y then 1 else 0)
  case AET.And(AET.Imm(x), AET.Imm(y)) =>
    AET.Imm(if x != 0 && y != 0 then 1 else 0)
  case AET.Or(AET.Imm(x), AET.Imm(y)) =>
    AET.Imm(if x != 0 || y != 0 then 1 else 0)
  case AET.Xor(AET.Imm(x), AET.Imm(y)) => AET.Imm(if x != y then 1 else 0)

  case AET.Sub(AET.Sub(e, AET.Imm(x)), AET.Imm(y)) =>
    AET.Sub(simplifyExpr(e), AET.Imm(x + y))
  case AET.Add(AET.Sub(e, AET.Imm(x)), AET.Imm(y)) =>
    AET.Sub(simplifyExpr(e), AET.Imm(y - x))
  case AET.Sub(AET.Add(e, AET.Imm(x)), AET.Imm(y)) =>
    AET.Add(simplifyExpr(e), AET.Imm(x - y))
  case AET.Add(AET.Add(e, AET.Imm(x)), AET.Imm(y)) =>
    AET.Add(simplifyExpr(e), AET.Imm(x + y))

  case AET.Sub(AET.Imm(x), AET.Sub(e, AET.Imm(y))) =>
    AET.Sub(AET.Imm(x + y), simplifyExpr(e))
  case AET.Add(AET.Imm(x), AET.Sub(e, AET.Imm(y))) =>
    AET.Add(AET.Imm(x + y), simplifyExpr(e))
  case AET.Sub(AET.Imm(x), AET.Add(e, AET.Imm(y))) =>
    AET.Sub(AET.Imm(x - y), simplifyExpr(e))
  case AET.Add(AET.Imm(x), AET.Add(e, AET.Imm(y))) =>
    AET.Add(AET.Imm(x + y), simplifyExpr(e))

  case e => e
}
