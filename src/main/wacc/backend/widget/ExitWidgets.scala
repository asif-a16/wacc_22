package wacc.backend.widget

import wacc.backend.Instr
import wacc.backend.Instr._
import wacc.backend.RealReg
import wacc.backend.RealReg._
import wacc.backend.Size._
import wacc.backend.Operand._

/** Class representing a widget for exiting the program.
  */
case class ExitWidget() extends Widget {

  override val name: String = "exit"

  /** Generates a sequence of instructions for the exit widget.
    *
    * @return
    *   A sequence of instructions.
    */
  override def generate(): Seq[Instr[RealReg]] = Seq(
    BuiltinLabel(name),
    Push(RBP(QWORD)),
    Mov(RBP(QWORD), RSP(QWORD)),
    And(RSP(QWORD), Imm(-16)),
    Call(PltLabel("exit")),
    Mov(RSP(QWORD), RBP(QWORD)),
    Pop(RBP(QWORD)),
    Ret()
  )

  override val sideEffects: Boolean = true
}
