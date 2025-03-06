package wacc.backend.widget

import wacc.backend.Instr
import wacc.backend.Instr._
import wacc.backend.RealReg
import wacc.backend.RealReg._
import wacc.backend.Size
import wacc.backend.Size._
import wacc.backend.Operand._


abstract class ArrWidget(override val name: String) extends Widget {

  val func: Instr[RealReg]
  override def generate(): Seq[Instr[RealReg]] = Seq[Instr[RealReg]](
    BuiltinLabel(name),
    Push(RBX(QWORD)),
    Test(R10(DWORD), R10(DWORD)),
    CMovl(RSI(QWORD), R10(QWORD)),
    Jl(BuiltinLabel("errOutOfBounds")),
    Mov(RBX(DWORD), MemoryBase(R9(QWORD), Imm(-4))),
    Cmp(R10(DWORD), RBX(DWORD)),
    CMovGe(RSI(QWORD), R10(QWORD)),
    Jge(BuiltinLabel("errOutOfBounds"))
  ) ++ Seq(func) ++ Seq(
    Pop(RBX(QWORD)),
    Ret()
  )

  override val dependencies: Seq[Widget] = Seq(ErrOutOfBoundsWidget())
}

case class ArrLoadWidget(val s: Size) extends ArrWidget(s"arrLoad${s.size}") {
  val func = Mov(R9(s), MemoryBaseIndex(R9(QWORD), R10(QWORD), Imm(s.size)))
}

case class ArrStoreWidget(val s: Size) extends ArrWidget(s"arrStore${s.size}") {
  val func = Mov(MemoryBaseIndex(R9(QWORD), R10(QWORD), Imm(s.size)), RAX(s))
}
