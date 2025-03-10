package wacc.decompiler.backend.aet

import wacc.decompiler.backend.cfa._
import wacc.decompiler.frontend._
import wacc.util.OptUnit

import scala.collection.mutable
import scala.util.matching.Regex

class RegisterFile(val consts: Set[String]) {
  private val parentState = mutable.Map[String, AETExpr]()
  val state = mutable.Map[String, AETExpr]()
  val pushStack: mutable.Stack[AETExpr] = mutable.Stack()
  val cmpUnit = OptUnit[(AETExpr, AETExpr)]()
  var jumpCond: AETExpr = AET.Imm(0)

  def copy(): RegisterFile = {
    val newRF = RegisterFile(consts)
    state.foreach { case (k, v) => newRF.parentState(k) = v }
    newRF
  }

  def createAsgns(): (Seq[AETInstr], Map[String, AETExpr]) = {
    // Only generate assignments for live variables
    val asgns = state
      .map { case (reg, expr) =>
        AET.Asgn(AET.Var(reg), expr)
      }
      .filter {
        case AET.Asgn(AET.Var(n), AET.Var(v)) if n == v => false
        case _                                          => true
      }
      .toSeq

    val finalState = state.map { case (reg, _) =>
      reg -> AET.Var(reg)
    }.toMap

    (asgns, finalState)
  }

  def mergeFrom(other: Map[String, AETExpr], newstate: RegisterFile): Unit = {
    other.foreach { case (reg, expr) =>
      state(reg) = expr
    }
    this.jumpCond = newstate.jumpCond
  }

  def write(reg: String, expr: AETExpr): Unit = {
    state(reg) = expr
  }

  def read(reg: String): AETExpr = {
    state.getOrElse(
      reg,
      parentState.getOrElse(reg, AET.Var(reg))
    )
  }

  def get(op: DeOperand): AETExpr = op match {
    case DeImm(imm) => AET.Imm(imm)
    case r: DeDst   => read(r.repr)
  }

  def lea(op: DeOperand): AETExpr = op match {
    case DeMemLabel(DeReg("rip"), x) if consts.contains(x) => AET.Const(x)
    case r: DeDst                                          => AET.Var(r.repr)
    case i: DeImm                                          => AET.Imm(i.value)
  }

  def dump(): Unit = {
    println("=== Final Register State ===")
    state.foreach { case (reg, expr) =>
      println(s"$reg = ${expr}")
    }
  }

  def finalExpr(reg: String): Option[AETExpr] = {
    (state ++ parentState).get(reg)
  }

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

val builtins: Map[Regex, (RegisterFile => AETInstr)] = Map(
  "_exit".r -> (r => AET.Exit(r.finalExpr("rdi").getOrElse(AET.Imm(0)))),
  "_read[ic]".r -> (r => {

    r.write("rax", AET.Var("input"))
    AET.Read(AET.Var("rax"))
  }),
  "_print[ibsc]".r -> (r =>
    AET.Print(r.finalExpr("rdi").getOrElse(AET.Imm(0)))
  ),
  "_println".r -> (_ => AET.Println())
)

object Converter {
  def processFunction(func: CFAFunction, consts: Set[String]): Seq[AETInstr] = {
    if (builtins.keySet.exists(_.matches(func.name))) {
      return Nil
    }
    val state = RegisterFile(consts)
    func.blocks.flatMap(processBlock(_, state, isTopLevel = true))
  }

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
        // Process condition first
        val i1 = processBlock(conditionBlock, state)
        val c = state.jumpCond

        // Create copies of the current state for both branches
        val ifState = state.copy()
        val elseState = state.copy()

        // Process both branches
        val i2 = ifBlocks.flatMap(processBlock(_, ifState))
        val i3 = elseBlocks.flatMap(processBlock(_, elseState))

        // Don't try to merge assignments — just emit the IfElse instr
        i1 ++ Seq(AET.IfElse(c, i2, i3))

      case CFALoop(conditionBlock, bodyBlocks) =>
        val finalCondState = state.copy()
        val i2 = processBlock(conditionBlock, finalCondState, isLoop = true)
        val c = finalCondState.jumpCond

        val finalBodyState = finalCondState.copy()
        val i3 = bodyBlocks.flatMap(b =>
          processBlock(b, finalBodyState, isLoop = true)
        )

        i2 ++ Seq(AET.While(c, i3))
    }
  }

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
        else AET.Var("undefined")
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
        nodes += builtins(matches.head)(regs)
      }

    case x: DeIgnore => ()

    case x => println(s"Unimplemented: $x")
  }
}
