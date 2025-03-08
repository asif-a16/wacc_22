package wacc.backend.widget

import wacc.backend.Instr
import wacc.backend.Instr._
import wacc.backend.RealReg
import wacc.backend.RealReg._
import wacc.backend.Size
import wacc.backend.Size._
import wacc.backend.Directive._
import wacc.backend.Operand._

/** Abstract class representing a read widget.
  *
  * @param name
  *   The name of the widget.
  * @param format
  *   The format string for reading input.
  * @param size
  *   The size of the data to be read.
  */
abstract case class ReadWidget(
    override val name: String,
    val format: String,
    val size: Size
) extends Widget {

  private val label = s"${name}_str0"

  /** Generates a sequence of instructions for the read widget.
    *
    * @return
    *   A sequence of instructions.
    */
  override def generate(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(format.length()),
    WidgetLabel(label),
    Asciz(format),
    Text(),
    BuiltinLabel(name),
    Push(RBP(QWORD)),
    Mov(RBP(QWORD), RSP(QWORD)),
    And(RSP(QWORD), Imm(-16)),
    Sub(RSP(QWORD), Imm(16)),
    Mov(MType(MemoryBase(RSP(QWORD))), RDI(size)),
    Lea(RSI(QWORD), MType(MemoryBase(RSP(QWORD)))),
    Lea(RDI(QWORD), MemoryBase(RIP(QWORD), WidgetLabel(label))),
    Mov(RAX(BYTE), Imm(0)),
    Call(PltLabel("scanf")),
    Mov(RAX(size), MType(MemoryBase(RSP(QWORD)))),
    Add(RSP(QWORD), Imm(16)),
    Mov(RSP(QWORD), RBP(QWORD)),
    Pop(RBP(QWORD)),
    Ret()
  )

  override val sideEffects: Boolean = true
}

/** Class representing a widget for reading integers.
  */
class ReadiWidget extends ReadWidget("readi", "%d", DWORD)

/** Class representing a widget for reading characters.
  */
class ReadcWidget extends ReadWidget("readc", " %c", BYTE)
