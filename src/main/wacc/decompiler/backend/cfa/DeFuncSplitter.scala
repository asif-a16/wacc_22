package wacc.decompiler.backend.cfa

import wacc.decompiler.frontend._

import scala.collection.mutable

/** Splits a sequence of `DeInstr` instructions into separate sequences, each
  * representing a function.
  *
  * This method processes a sequence of instructions and identifies function
  * boundaries based on labels and return instructions. It collects all labels
  * that are used in `DeCall` and `DeGlobl` instructions, then iterates through
  * the instructions to split them into separate functions.
  *
  * @param instrs
  *   The sequence of `DeInstr` instructions to be split.
  * @return
  *   A sequence of sequences, where each inner sequence represents a function.
  */
def splitFuncs(instrs: Seq[DeInstr]): Seq[Seq[DeInstr]] = {
  val allLabels = instrs.collect {
    case DeCall(l)  => l
    case DeGlobl(l) => l
  }

  val allFuncs = mutable.ListBuffer[Seq[DeInstr]]()
  val currentFunc = mutable.ListBuffer[DeInstr]()

  for (instr <- instrs) {
    instr match {
      case DeLabel(label) if allLabels.contains(label) =>
        currentFunc.clear()
      case ret: DeRet =>
        allFuncs += currentFunc.toSeq :+ ret
      case _ =>
    }
    currentFunc += instr
  }

  allFuncs.toSeq
}
