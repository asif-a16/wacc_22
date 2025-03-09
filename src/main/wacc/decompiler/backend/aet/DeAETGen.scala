package wacc.decompiler.backend.aet

import wacc.decompiler.backend.cfa._
import wacc.decompiler.frontend._
import wacc.util.OptUnit

import scala.collection.mutable

class RegisterFile {
  private val regVersions = mutable.Map[String, Int]().withDefaultValue(0)
  private val state = mutable.Map[String, AETExpr]()
  val pushStack: mutable.Stack[AETExpr] = mutable.Stack()
  val cmpUnit = OptUnit[(AETExpr, AETExpr)]()

  def copy(): RegisterFile = {
    val newRF = new RegisterFile
    regVersions.foreach { case (k, v) => newRF.regVersions(k) = v }
    state.foreach { case (k, v) => newRF.state(k) = v }
    newRF
  }

  def write(reg: String, expr: AETExpr): Unit = {
    val ver = regVersions(reg) + 1
    regVersions(reg) = ver
    val versioned = s"${reg}_$ver"
    state(versioned) = expr
  }

  def read(reg: String): AETExpr = {
    val ver = regVersions(reg)
    val versioned = s"${reg}_$ver"
    state.getOrElse(versioned, AET.Var(s"${reg}_$ver"))
  }

  def get(op: DeOperand): AETExpr = op match {
    case DeImm(imm) => AET.Imm(imm)
    case r: DeDst   => read(r.repr)
  }

  def dump(): Unit = {
    println("=== Final Register State ===")
    state.foreach { case (reg, expr) =>
      println(s"$reg = ${expr}")
    }
  }

  def finalExpr(reg: String): Option[AETExpr] = {
    val ver = regVersions(reg)
    state.get(s"${reg}_$ver")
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

val builtins: Map[String, (RegisterFile => AETInstr)] = Map(
  "_exit" -> (r => AET.Exit(r.finalExpr("rdi").getOrElse(AET.Imm(0))))
)

object Converter {
  def processFunction(func: CFAFunction): Seq[AETInstr] = {
    if (builtins.contains(func.name)) {
      return Nil
    }
    val state = new RegisterFile
    func.blocks.flatMap(processBlock(_, state)._1)
  }

  def processBlock(block: CFABlock, state: RegisterFile): (Seq[AETInstr], Option[AETExpr]) = {
    block match {
      case CFAInstrs(instrs) =>
        val builder = mutable.ListBuffer[AETInstr]()
        instrs.foreach(processInstr(_, state, builder))
        (builder.result(), state.finalExpr("rax"))

      case CFAIfElse(conditionBlock, ifBlock, elseBlock) =>
        val condState = state.copy()
        val i1 = processBlock(conditionBlock, condState)

        val ifState = state.copy()
        val i2 = processBlock(ifBlock, ifState)

        val elseState = state.copy()
        val i3 = processBlock(elseBlock, elseState)

        // Naive merge: dump all paths for now
        println(">>> IF branch")
        ifState.dump()
        println(">>> ELSE branch")
        elseState.dump()
        (Seq(AET.IfElse(i1._2.get, i2._1, i3._1)), None)

      case CFALoop(preconditions, conditionBlock, bodyBlocks) =>
        val preState = state.copy()
        val i1s = preconditions.map(processBlock(_, preState)._1)

        val condState = preState.copy()
        val i2 = processBlock(conditionBlock, condState)

        val bodyState = condState.copy()
        val i3 = bodyBlocks.map(processBlock(_, bodyState)._1)

        println(">>> LOOP body state:")
        bodyState.dump()
        (i1s.flatten ++ Seq(AET.While(i2._2.get, i3.flatten)), None)
    }
  }

  def processInstr(
      instr: DeInstr,
      regs: RegisterFile,
      nodes: mutable.ListBuffer[AETInstr]
  ) = instr match {
    case DeMov(d, s) => regs.write(d.repr, regs.get(s))
    case DeLea(d, s) => regs.write(d.repr, AET.Var(s.repr))

    case DeAdd(d, s)   => regs.write(d.repr, AET.Add(regs.get(d), regs.get(s)))
    case DeSub(d, s)   => regs.write(d.repr, AET.Sub(regs.get(d), regs.get(s)))
    case DeIMul(d, s)  => regs.write(d.repr, AET.Mul(regs.get(d), regs.get(s)))
    case DeAnd(d, s)   => regs.write(d.repr, AET.And(regs.get(d), regs.get(s)))
    case DeOr(d, s)    => regs.write(d.repr, AET.Or(regs.get(d), regs.get(s)))
    case DeXor(d, s)   => regs.write(d.repr, AET.Xor(regs.get(d), regs.get(s)))
    
    case DeNeg(d)      => regs.write(d.repr, AET.Neg(regs.get(d)))
    case DeNot(d)      => regs.write(d.repr, AET.Not(regs.get(d)))

    case DeCmp(s1, s2) => regs.cmpUnit.push((regs.get(s1), regs.get(s2)))

    case DePush(s) => regs.pushStack.push(regs.get(s))
    case DePop(d) =>
      val expr =
        if (regs.pushStack.nonEmpty) regs.pushStack.pop()
        else AET.Var("undefined")
      regs.write(d.repr, expr)


    // The following cases are rather fake.

    // case DeJmp(label) =>
    //   nodes += AET.Jump(label, AET.Imm(1))

    // case DeJe(label) =>
    //   nodes += AET.Jump(label, regs.cmpUnitOr(AET.Eq(_, _), true))

    // case DeJne(label) =>
    //   nodes += AET.Jump(label, regs.cmpUnitOr(AET.Neq(_, _), true))

    // case DeJg(label) =>
    //   nodes += AET.Jump(label, regs.cmpUnitOr(AET.Gt(_, _), false))

    // case DeLabel(name) =>
    //   nodes += AET.Label(name)

    case DeCall(label) =>
      if (builtins.contains(label)) {
        nodes += builtins(label)(regs)
      } else {
        nodes += AET.Call(label, Seq())
      }

    case x : DeIgnore => ()

    case x => println(s"Unimplemented: $x")
  }

}
