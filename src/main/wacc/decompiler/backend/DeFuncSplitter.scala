package wacc.decompiler.backend

import wacc.decompiler.frontend._

import wacc.frontend.ast.Expr.Expr
import wacc.frontend.ast.Expr.StrLiteral

import scala.collection.mutable


def splitFuncs(instrs: Seq[DeInstr]): (Seq[Seq[DeInstr]], Map[String, Expr]) = {
  val allLabels = instrs.collect {
    case DeCall(l)  => l
    case DeGlobl(l) => l
  }

  val allFuncs = mutable.ListBuffer[Seq[DeInstr]]()
  val currentFunc = mutable.ListBuffer[DeInstr]()

  var inRoData = false
  var inText = false
  val labelToConstant = mutable.Map[String, Expr]()
  var lastLabel: Option[String] = None

  for (instr <- instrs) {
    instr match {
      case DeSection(".rodata") =>
        inRoData = true
        inText = false

      case DeText(_) =>
        inText = true
        inRoData = false

      case DeLabel(label) if inRoData =>
        lastLabel = Some(label)

      case DeAsciz(value) if inRoData && lastLabel.isDefined =>
        labelToConstant(lastLabel.get) = StrLiteral(value)
        lastLabel = None

      case DeLabel(label) if inText && labelToConstant.contains(label) =>
        currentFunc.clear()
      case DeLabel(label) if allLabels.contains(label) =>
        currentFunc.clear()
      case ret: DeRet =>
        allFuncs += currentFunc.toSeq :+ ret
      case _ =>
    }
    currentFunc += instr
  }

  (allFuncs.toSeq, labelToConstant.toMap)
}
