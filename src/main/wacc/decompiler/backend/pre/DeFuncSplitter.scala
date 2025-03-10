package wacc.decompiler.backend.pre

import wacc.decompiler.frontend._
import wacc.decompiler.backend.map._

import scala.collection.mutable

/** Splits a sequence of DeInstr instructions into separate functions and maps
  * constants to WaccExpr expressions.
  *
  * @param instrs
  *   A sequence of DeInstr instructions to be split.
  * @return
  *   A tuple containing:
  *   - A sequence of sequences, where each inner sequence represents a
  *     function's instructions.
  *   - A map of constants where keys are function names (strings) and values
  *     are WaccExpr expressions.
  */
def splitFuncs(
    instrs: Seq[DeInstr]
): (Seq[Seq[DeInstr]], Map[String, WaccExpr]) = {
  val allLabels = instrs.collect {
    case DeCall(l)  => l
    case DeGlobl(l) => l
  }

  val allFuncs = mutable.ListBuffer[Seq[DeInstr]]()
  val currentFunc = mutable.ListBuffer[DeInstr]()

  var inRoData = false
  var inText = false
  val labelToConstant = mutable.Map[String, WaccExpr]()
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
        labelToConstant(lastLabel.get) = Wacc.WString(value)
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
