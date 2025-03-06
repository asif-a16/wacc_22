package wacc.backend.widget

import wacc.backend.Instr
import wacc.backend.Instr._
import wacc.backend.RealReg
import wacc.backend.RealReg._
import wacc.backend.Size._
import wacc.backend.Operand._


case class MallocWidget() extends Widget {

  override val name: String = "malloc"

  override def generate(): Seq[Instr[RealReg]] = Seq(
    BuiltinLabel(name),
    Push(RBP(QWORD)),
    Mov(RBP(QWORD), RSP(QWORD)),
    And(RSP(QWORD), Imm(-16)),
    Call(PltLabel("malloc")),
    Cmp(RAX(QWORD), Imm(0)),
    Je(BuiltinLabel("errOutOfMemory")),
    Mov(RSP(QWORD), RBP(QWORD)),
    Pop(RBP(QWORD)),
    Ret()
  )

  override val dependencies: Seq[Widget] = Seq(ErrOutOfMemory())
}

abstract case class SomeFreeWidget(override val name: String) extends Widget {

  val extra: Seq[Instr[RealReg]] = Seq()

  override def generate(): Seq[Instr[RealReg]] = Seq[Instr[RealReg]](
    BuiltinLabel(name),
    Push(RBP(QWORD)),
    Mov(RBP(QWORD), RSP(QWORD)),
    And(RSP(QWORD), Imm(-16))
  ) ++ extra ++ Seq(
    Call(PltLabel("free")),
    Mov(RSP(QWORD), RBP(QWORD)),
    Pop(RBP(QWORD)),
    Ret()
  )
}

class FreeWidget extends SomeFreeWidget("free")

class FreePairWidget extends SomeFreeWidget("freepair") {
  override val extra: Seq[Instr[RealReg]] = Seq(
    Cmp(RDI(QWORD), Imm(0)),
    Je(BuiltinLabel("errNull"))
  )

  override val dependencies: Seq[Widget] = Seq(ErrNullWidget())
}
