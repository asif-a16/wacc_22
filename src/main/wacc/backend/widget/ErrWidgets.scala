package wacc.backend.widget

import wacc.backend.Instr
import wacc.backend.Instr._
import wacc.backend.RealReg
import wacc.backend.RealReg._
import wacc.backend.Size._
import wacc.backend.Directive._
import wacc.backend.Operand._

/** Abstract class representing an error widget.
  *
  * @param name
  *   The name of the widget.
  * @param format
  *   The format string for the error message.
  */
abstract case class ErrWidget(override val name: String, val format: String)
    extends Widget {

  private val label = s"${name}_str0"

  /** Generates a sequence of instructions for the error widget.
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
    And(RSP(QWORD), Imm(-16)),
    Lea(RDI(QWORD), MemoryBase(RIP(QWORD), WidgetLabel(label))),
    Call(BuiltinLabel("prints")),
    Mov(RDI(BYTE), Imm(-1)),
    Call(PltLabel("exit"))
  )

  override val dependencies: Seq[Widget] = Seq(PrintsWidget())
}

/** Class representing an error widget for integer overflow.
  */
class ErrOverflowWidget
    extends ErrWidget(
      "errOverflow",
      "fatal error: integer overflow or underflow occurred\\n"
    )

/** Class representing an error widget for division by zero.
  */
class ErrDivZeroWidget
    extends ErrWidget(
      "errDivZero",
      "fatal error: division or modulo by zero\\n"
    )

/** Class representing an error widget for invalid ASCII characters.
  */
class ErrBadCharWidget
    extends ErrWidget("errBadChar", "fatal error: invalid ascii character\\n")

/** Class representing an error widget for array index out of bounds.
  */
class ErrOutOfBoundsWidget
    extends ErrWidget(
      "errOutOfBounds",
      "fatal error: array index out of bounds\\n"
    )

/** Class representing an error widget for null pair dereference or free.
  */
class ErrNullWidget
    extends ErrWidget(
      "errNull",
      "fatal error: null pair dereferenced or freed\\n"
    )

/** Class representing an error widget for out of memory.
  */
class ErrOutOfMemory
    extends ErrWidget("errOutOfMemory", "fatal error: out of memory\\n")
