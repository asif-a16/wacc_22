package wacc.decompiler.backend.aet

import wacc.decompiler.backend.cfa._
import wacc.decompiler.frontend._
import wacc.util.OptUnit

import scala.collection.mutable
import scala.util.matching.Regex

class RegisterFile(val consts: Set[String]) {
  private val regVersions = mutable.Map[String, Int]().withDefaultValue(0)
  private val parentState = mutable.Map[String, AETExpr]()
  private val state = mutable.Map[String, AETExpr]()
  val pushStack: mutable.Stack[AETExpr] = mutable.Stack()
  val cmpUnit = OptUnit[(AETExpr, AETExpr)]()
  var jumpCond: AETExpr = AET.Imm(0)

  def copy(): RegisterFile = {
    val newRF = RegisterFile(consts)
    regVersions.foreach { case (k, v) => newRF.regVersions(k) = v }
    state.foreach { case (k, v) => newRF.parentState(k) = v }
    newRF
  }

  def createAsgns(): (Seq[AETInstr], Map[String, AETExpr]) = {
    val asgns = state.map { case (reg, expr) =>
      AET.Asgn(AET.Var(getVersioned(reg)), expr)
    }.toSeq
    val finalState = state.map { case (reg, expr) =>
      getVersioned(reg) -> AET.Var(getVersioned(reg))
    }.toMap
    (asgns, finalState)
  }

  def mergeFrom(other: Map[String, AETExpr], jumpCond: AETExpr): Unit = {
    other.foreach { case (reg, expr) =>
      state(reg) = expr
    }
    this.jumpCond = jumpCond
  }

  def getVersioned(reg: String): String =
    s"${reg}_${regVersions(reg)}"

  def write(reg: String, expr: AETExpr): Unit = {
    val ver = regVersions(reg) + 1
    regVersions(reg) = ver
    val versioned = s"${reg}_$ver"
    state(versioned) = expr
  }

  def read(reg: String): AETExpr = {
    val ver = regVersions(reg)
    val versioned = s"${reg}_$ver"
    state.getOrElse(
      versioned,
      parentState.getOrElse(versioned, AET.Var(s"${reg}_$ver"))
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
    val ver = regVersions(reg)
    (state ++ parentState).get(s"${reg}_$ver")
  }

  def cmpUnitOr(
      cons: (AETExpr, AETExpr) => AETExpr,
      default: Boolean
  ): AETExpr = {
    if (cmpUnit.exists) {
      val (lhs, rhs) = cmpUnit.pop()
      cons(lhs, rhs)
    } else {
      AET.Imm(if default then 1 else 0)
    }
  }
}

val builtins: Map[Regex, (RegisterFile => AETInstr)] = Map(
  "_exit".r -> (r => AET.Exit(r.finalExpr("rdi").getOrElse(AET.Imm(0)))),
  "_read[ic]".r -> (r => AET.Read(AET.Var(r.getVersioned("rax")))),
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
    func.blocks.flatMap(processBlock(_, state))
  }

  def processBlock(block: CFABlock, state: RegisterFile): Seq[AETInstr] = {
    block match {
      case CFAInstrs(instrs) =>
        val builder = mutable.ListBuffer[AETInstr]()
        val newstate = state.copy()
        instrs.foreach(processInstr(_, newstate, builder))
        val (stmts, updates) = newstate.createAsgns()
        state.mergeFrom(updates, newstate.jumpCond)
        stmts ++ builder.result()

      case CFAIfElse(conditionBlock, ifBlock, elseBlock) =>
        val i1 = processBlock(conditionBlock, state)
        val c = state.jumpCond
        val i2 = processBlock(ifBlock, state)
        val i3 = processBlock(elseBlock, state)
        i1 ++ Seq(AET.IfElse(c, i2, i3))

      case CFALoop(preconditions, conditionBlock, bodyBlocks) =>
        val i1s = preconditions.map(processBlock(_, state))
        val i2 = processBlock(conditionBlock, state)
        val c = state.jumpCond
        val i3 = bodyBlocks.map(processBlock(_, state))
        i1s.flatten ++ i2 ++ Seq(AET.While(c, i3.flatten))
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

    case DeCmp(s1, s2) => regs.cmpUnit.push((regs.get(s1), regs.get(s2)))

    case DePush(s) => regs.pushStack.push(regs.get(s))
    case DePop(d) =>
      val expr =
        if (regs.pushStack.nonEmpty) regs.pushStack.pop()
        else AET.Var("undefined")
      regs.write(d.repr, expr)

    case DeJmp(_) =>
      regs.jumpCond = AET.Imm(1)

    case DeJe(_) =>
      regs.jumpCond = regs.cmpUnitOr(AET.Eq(_, _), true)

    case DeJne(_) =>
      regs.jumpCond = regs.cmpUnitOr(AET.Neq(_, _), true)

    case DeJg(_) =>
      regs.jumpCond = regs.cmpUnitOr(AET.Gt(_, _), false)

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
