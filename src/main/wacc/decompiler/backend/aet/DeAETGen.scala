package wacc.decompiler.backend.aet

import wacc.decompiler.backend.cfa._
import wacc.decompiler.frontend._
import wacc.util.OptUnit

import scala.collection.mutable
import scala.util.matching.Regex
import wacc.decompiler.backend.map.Type

/** Represents a register file used in the decompiler backend.
  * @param consts
  *   A set of constant strings.
  */
class RegisterFile(val consts: Set[String]) {
  private val parentState = mutable.Map[String, AETExpr]()
  val state = mutable.Map[String, AETExpr]()
  val pushStack: mutable.Stack[AETExpr] = mutable.Stack()
  val cmpUnit = OptUnit[(AETExpr, AETExpr)]()
  var jumpCond: AETExpr = AET.Imm(0)

  /** Creates a copy of the current RegisterFile.
    * @return
    *   A new RegisterFile instance.
    */
  def copy(): RegisterFile = {
    val newRF = RegisterFile(consts)
    state.foreach { case (k, v) => newRF.parentState(k) = v }
    newRF
  }

  /** Creates assignments from the current state.
    * @return
    *   A tuple containing a sequence of AETInstr and a map of final state.
    */
  def createAsgns(): (Seq[AETInstr], Map[String, AETExpr]) = {
    val asgns = state
      .collect { case (reg, expr) =>
        AET.Asgn(AET.Var(reg), expr)
      }
      .filter {
        case AET.Asgn(AET.Var(n), AET.Var(v)) if n == v => false
        case _ => true
      }
      .toSeq

    val finalState = state.map { case (reg, _) =>
      reg -> AET.Var(reg)
    }.toMap

    (asgns, finalState)
  }

  /** Merges the state from another RegisterFile.
    * @param other
    *   The other state to merge from.
    * @param newstate
    *   The new RegisterFile state.
    */
  def mergeFrom(other: Map[String, AETExpr], newstate: RegisterFile): Unit = {
    other.foreach { case (reg, expr) =>
      state(reg) = expr
    }
    this.jumpCond = newstate.jumpCond
  }

  /** Writes an expression to a register.
    * @param reg
    *   The register name.
    * @param expr
    *   The expression to write.
    */
  def write(reg: String, expr: AETExpr): Unit = {
    state(reg) = expr
  }

  /** Reads an expression from a register.
    * @param reg
    *   The register name.
    * @return
    *   The expression read from the register.
    */
  def read(reg: String): AETExpr = {
    state.getOrElse(
      reg,
      parentState.getOrElse(reg, AET.Var(reg))
    )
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
    case i: DeImm                                          => AET.Imm(i.value)
  }

  /** Dumps the final register state to the console.
    */
  def dump(): Unit = {
    println("=== Final Register State ===")
    state.foreach { case (reg, expr) =>
      println(s"$reg = ${expr}")
    }
  }

  /** Gets the final expression for a register.
    * @param reg
    *   The register name.
    * @return
    *   An option containing the final AETExpr.
    */
  def finalExpr(reg: String): Option[AETExpr] = {
    Some(AET.Var(reg))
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
      jumpCond = AET.Or(cons(lhs, rhs), jumpCond)
    } else {
      jumpCond = AET.Or(AET.Imm(if default then 1 else 0), jumpCond)
    }
  }
}

/** A map of built-in functions with their corresponding AETInstr generators.
  */
val builtins: Map[Regex, ((String, RegisterFile) => AETInstr)] = Map(
  "_exit".r -> ((_, r) => AET.Exit(r.finalExpr("rdi").getOrElse(AET.Imm(0)))),
  "_read[ic]".r -> ((s, r) => {
    val t = if (s.endsWith("i")) Type.TInt else Type.TChar
    r.write("rax", AET.Var("input"))
    AET.Read(t, AET.Var("rax"))
  }),
  "_print[ibsc]".r -> ((s, r) =>
    val t = s.last match {
      case 'i' => Type.TInt
      case 'b' => Type.TBool
      case 's' => Type.TString
      case 'c' => Type.TChar
    }
    AET.Print(t, r.finalExpr("rdi").getOrElse(AET.Imm(0)))
  ),
  "_println".r -> ((_, _) => AET.Println())
)

/** Object containing methods to convert CFA to AET.
  */
object Converter {

  /** Processes a CFA function and converts it to a sequence of AET
    * instructions.
    * @param func
    *   The CFA function.
    * @param consts
    *   A set of constant strings.
    * @return
    *   A sequence of AET instructions.
    */
  def processFunction(func: CFAFunction, consts: Set[String]): Seq[AETInstr] = {
    if (builtins.keySet.exists(_.matches(func.name))) {
      return Nil
    }
    val state = RegisterFile(consts)
    func.blocks.flatMap(processBlock(_, state, isTopLevel = true))
  }

  /** Processes a CFA block and converts it to a sequence of AET instructions.
    * @param block
    *   The CFA block.
    * @param state
    *   The current RegisterFile state.
    * @param isTopLevel
    *   Whether the block is at the top level.
    * @param isLoop
    *   Whether the block is part of a loop.
    * @return
    *   A sequence of AET instructions.
    */
  def processBlock(
      block: CFABlock,
      state: RegisterFile,
      isTopLevel: Boolean = false,
      isLoop: Boolean = false
  ): Seq[AETInstr] = {
    block match {
      case CFAInstrs(instrs) =>
        val builder = mutable.ListBuffer[AETInstr]()
        val newstate = state.copy()
        instrs.foreach(processInstr(_, newstate, builder))

        val (stmts, updates) = newstate.createAsgns()
        state.mergeFrom(updates, newstate)
        stmts ++ builder.result()

      case CFAIfElse(conditionBlock, ifBlocks, elseBlocks) =>
        val i1 = processBlock(conditionBlock, state)
        val c = state.jumpCond

        val ifState = state.copy()
        val elseState = state.copy()

        val i2 = ifBlocks.flatMap(processBlock(_, ifState))
        val i3 = elseBlocks.flatMap(processBlock(_, elseState))

        i1 ++ Seq(AET.IfElse(c, i2, i3))

      case CFALoop(conditionBlock, bodyBlocks) =>
        val condState = state.copy()
        val i2 = processBlock(conditionBlock, condState, isLoop = true)
        val c = condState.jumpCond

        val bodyState = condState.copy()
        val i3 =
          bodyBlocks.flatMap(b => processBlock(b, bodyState, isLoop = true))

        i2 ++ Seq(AET.While(c, i3))
    }
  }

  /** Processes a single CFA instruction and updates the RegisterFile state.
    * @param instr
    *   The CFA instruction.
    * @param regs
    *   The current RegisterFile state.
    * @param nodes
    *   A buffer to collect AET instructions.
    */
  def processInstr(
      instr: DeInstr,
      regs: RegisterFile,
      nodes: mutable.ListBuffer[AETInstr]
  ) = instr match {
    case DeMov(d, s) => regs.write(d.repr, regs.get(s))
    case DeLea(d, s) => regs.write(d.repr, regs.lea(s))

    case DeAdd(d, s)  => regs.write(d.repr, AET.Add(regs.get(d), regs.get(s)))
    case DeSub(d, s)  => regs.write(d.repr, AET.Sub(regs.get(d), regs.get(s)))
    case DeIMul(d, s) => regs.write(d.repr, AET.Mul(regs.get(d), regs.get(s)))

    // Divides register rax by the source operand and stores the result in rax
    case DeIDiv(src) =>
      regs.write("rax", AET.Div(regs.read("rax"), regs.get(src)))
      regs.write("rdx", AET.Mod(regs.read("rax"), regs.get(src)))

    case DeAnd(d, s)  => regs.write(d.repr, AET.And(regs.get(d), regs.get(s)))
    case DeOr(d, s)   => regs.write(d.repr, AET.Or(regs.get(d), regs.get(s)))
    case DeXor(d, s)  => regs.write(d.repr, AET.Xor(regs.get(d), regs.get(s)))

    case DeNeg(d) => regs.write(d.repr, AET.Neg(regs.get(d)))
    case DeNot(d) => regs.write(d.repr, AET.Not(regs.get(d)))

    case DeCmp(s1, s2) =>
      regs.jumpCond = AET.Imm(0)
      regs.cmpUnit.push((regs.get(s1), regs.get(s2)))

    case DePush(s) => regs.pushStack.push(regs.get(s))
    case DePop(d) =>
      val expr =
        if (regs.pushStack.nonEmpty) regs.pushStack.pop()
        else AET.Empty()
      regs.write(d.repr, expr)

    case DeJmp(_) =>
      regs.jumpCond = AET.Imm(1)

    case DeJe(_) =>
      regs.cmpUnitOr(AET.Eq(_, _), true)

    case DeJne(_) =>
      regs.cmpUnitOr(AET.Neq(_, _), true)

    case DeJg(_) =>
      regs.cmpUnitOr(AET.Gt(_, _), false)

    case DeJge(_) =>
      regs.cmpUnitOr(AET.Gte(_, _), false)

    case DeJl(_) =>
      regs.cmpUnitOr(AET.Lt(_, _), false)

    case DeJle(_) =>
      regs.cmpUnitOr(AET.Lte(_, _), false)

    case DeCall(label) =>
      val matches = builtins.keySet.filter(_.matches(label))
      if (matches.size > 1) {
        println(s"[WARNING] Multiple matches for $label: $matches")
      } else if (matches.isEmpty) {
        nodes += AET.Call(label, Seq())
      } else {
        nodes += builtins(matches.head)(label, regs)
      }

    case x: DeIgnore => ()

    case x => println(s"Unimplemented: $x")
  }
}
