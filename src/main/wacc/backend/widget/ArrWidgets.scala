package wacc.backend.widget

import wacc.backend.Instr
import wacc.backend.Instr._
import wacc.backend.RealReg
import wacc.backend.RealReg._
import wacc.backend.Size
import wacc.backend.Size._
import wacc.backend.Operand._

/** Abstract class representing an array widget.
  *
  * @param name
  *   The name of the widget.
  */
abstract class ArrWidget(override val name: String) extends Widget {

  /** The function instruction for the array widget.
    */
  val func: Instr[RealReg]

  /** Generates a sequence of instructions for the array widget.
    *
    * @return
    *   A sequence of instructions.
    */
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

/** Class representing a widget for loading array elements.
  *
  * @param s
  *   The size of the elements to be loaded.
  */
case class ArrLoadWidget(val s: Size) extends ArrWidget(s"arrLoad${s.size}") {
  val func =
    Mov(R9(s), MType(MemoryBaseIndex(R9(QWORD), R10(QWORD), Imm(s.size, s))))
}

/** Class representing a widget for storing array elements.
  *
  * @param s
  *   The size of the elements to be stored.
  */
case class ArrStoreWidget(val s: Size) extends ArrWidget(s"arrStore${s.size}") {
  val func =
    Mov(MType(MemoryBaseIndex(R9(QWORD), R10(QWORD), Imm(s.size))), RAX(s))
}
