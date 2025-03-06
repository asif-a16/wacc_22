package wacc.backend.widget

import wacc.backend.Instr
import wacc.backend.Instr._
import wacc.backend.RealReg
import wacc.backend.RealReg._
import wacc.backend.Size
import wacc.backend.Size._
import wacc.backend.Directive._
import wacc.backend.Operand._

abstract class ErrWidget(val name: String, val format: String) extends Widget {

  private val label = s"${name}_str0"

  override def generate(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(format.length()),
    WidgetLabel(label),
    Asciz(format),
    Text(),
    BuiltinLabel(name),
    And(RSP(QWORD), Imm(-16)),
    Lea(RDI(QWORD), MemoryBase(RIP(QWORD), WidgetLabel(label))),
    Call(BuiltinLabel("prints")),
    Mov(RDI(BYTE), Imm(-1)),
    Call(PltLabel("exit"))
  )

  override def dependencies(): Seq[Widget] = Seq(PrintsWidget())
}

class ErrOverflowWidget extends ErrWidget("errOverflow", "fatal error: integer overflow or underflow occurred\\n")

class ErrDivZeroWidget extends ErrWidget("errDivZero", "fatal error: division or modulo by zero\\n")

class ErrBadCharWidget extends ErrWidget("errBadChar", "fatal error: invalid ascii character\\n")

class ErrOutOfBoundsWidget extends ErrWidget("errOutOfBounds", "fatal error: array index out of bounds\\n")

class ErrNullWidget extends ErrWidget("errNull", "fatal error: null pair dereferenced or freed\\n")

class ErrOutOfMemory extends ErrWidget("errOutOfMemory", "fatal error: out of memory\\n")
