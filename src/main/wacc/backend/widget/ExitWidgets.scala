package wacc.backend.widget

import wacc.backend.Instr
import wacc.backend.Instr._
import wacc.backend.RealReg
import wacc.backend.RealReg._
import wacc.backend.Size._
import wacc.backend.Operand._


case class ExitWidget() extends Widget {

  override val name: String = "exit"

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
}
