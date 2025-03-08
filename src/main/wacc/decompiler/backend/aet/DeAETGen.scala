package wacc.decompiler.backend.aet

import wacc.decompiler.frontend._
import scala.collection.mutable.Stack
import wacc.util.OptUnit

def convertToAETNodes(instructions: Seq[DeInstr]): Seq[AETNode] = {
  val stack = Stack[AETExpr]()
  val cmpUnit = OptUnit[(AETExpr, AETExpr)]()
  val nodes = List.newBuilder[AETNode]
  var varCounter = 0

  def nextVar(): AET.Var = {
    val v = AET.Var(varCounter)
    varCounter += 1
    v
  }

  def cmpStackOr(cons: (AETExpr, AETExpr) => AETExpr, default: Boolean) =
    if (cmpUnit.exists) {
      val (lhs, rhs) = cmpUnit.pop()
      cons(lhs, rhs)
    } else {
      AET.Imm(if default then 1 else 0)
    }

  instructions.foreach {
    case DeMov(d: DeReg, s: DeImm) =>
      val variable = nextVar()
      nodes += AET.Asgn(variable, AET.Imm(s.value))
      stack.push(variable)

    case DeMov(d: DeReg, s: DeReg) =>
      val variable = nextVar()
      nodes += AET.Asgn(variable, AET.Var(varCounter))
      stack.push(variable)

    case DeAdd(d: DeReg, s: DeOperand) =>
      val rhs = stack.pop()
      val lhs = stack.pop()
      stack.push(AET.Add(lhs, rhs))

    case DeSub(d: DeReg, s: DeOperand) =>
      val rhs = stack.pop()
      val lhs = stack.pop()
      stack.push(AET.Sub(lhs, rhs))

    case DeIMul(d: DeReg, s: DeOperand) =>
      val rhs = stack.pop()
      val lhs = stack.pop()
      stack.push(AET.Mul(lhs, rhs))

    case DeCmp(s1: DeOperand, s2: DeOperand) =>
      val rhs = stack.pop()
      val lhs = stack.pop()
      cmpUnit.push((lhs, rhs))

    case DeJmp(label) =>
      nodes += AET.Jump(label, AET.Imm(1))

    case DeJe(label) =>
      nodes += AET.Jump(label, cmpStackOr(AET.Eq(_, _), true))

    case DeJne(label) =>
      nodes += AET.Jump(label, cmpStackOr(AET.Neq(_, _), true))

    case DeJg(label) =>
      nodes += AET.Jump(label, cmpStackOr(AET.Gt(_, _), false))

    case DeLabel(name) =>
      nodes += AET.Label(name)

    case x => println(s"Unimplemented: $x")
  }

  nodes.result()
}
