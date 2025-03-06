package wacc.backend.widget

import wacc.backend.Instr
import wacc.backend.Instr._
import wacc.backend.RealReg
import wacc.backend.RealReg._
import wacc.backend.Size._
import wacc.backend.Directive._
import wacc.backend.Operand._

/** Abstract class representing a print widget.
  */
abstract class PrintWidget extends Widget {

  /** The name of the print widget.
    */
  val name: String

  /** The format strings used by the print widget.
    */
  val format: Seq[String]

  /** The name of the call instruction.
    */
  val call = "printf"

  /** The sequence of instructions for moving data.
    */
  val mov: Seq[Instr[RealReg]] = Seq(Mov(RSI(DWORD), RDI(DWORD)))

  /** Generates the format instructions.
    * @return
    *   A sequence of instructions for the format strings.
    */
  private def formats(): Seq[Instr[RealReg]] = format.flatMap(f =>
    Seq(
      IntDir(f.length()),
      WidgetLabel(s"${name}_str${format.indexOf(f)}"),
      Asciz(f)
    )
  )

  /** Generates the instructions for the print widget.
    * @return
    *   A sequence of instructions.
    */
  override def generate(): Seq[Instr[RealReg]] =
    Section(".rodata") +: (formats() ++ Seq[Instr[RealReg]](
      Text(),
      BuiltinLabel(name),
      Push(RBP(QWORD)),
      Mov(RBP(QWORD), RSP(QWORD)),
      And(RSP(QWORD), Imm(-16))
    ) ++ mov ++ Seq[Instr[RealReg]](
      Lea(
        RDI(QWORD),
        MemoryBase(RIP(QWORD), WidgetLabel(s"${name}_str${format.length - 1}"))
      ),
      Mov(RAX(BYTE), Imm(0)),
      Call(PltLabel(call)),
      Mov(RDI(QWORD), Imm(0)),
      Call(PltLabel("fflush")),
      Mov(RSP(QWORD), RBP(QWORD)),
      Pop(RBP(QWORD)),
      Ret()
    ))

  /** Returns the dependencies of the print widget.
    * @return
    *   An empty sequence of widgets.
    */
  override def dependencies(): Seq[Widget] = Nil
}

/** Class representing a print integer widget.
  */
class PrintiWidget extends PrintWidget {
  val name = "printi"
  val format = Seq("%d")
}

/** Class representing a print character widget.
  */
class PrintcWidget extends PrintWidget {
  val name = "printc"
  val format = Seq("%c")
}

/** Class representing a print pointer widget.
  */
class PrintpWidget extends PrintWidget {
  val name = "printp"
  val format = Seq("%p")
}

/** Class representing a print string widget.
  */
class PrintsWidget extends PrintWidget {
  val name = "prints"
  val format = Seq("%.*s")

  /** The sequence of instructions for moving data specific to string printing.
    */
  override val mov: Seq[Instr[RealReg]] = Seq(
    Mov(RDX(QWORD), RDI(QWORD)),
    Mov(RSI(DWORD), MType(MemoryBase(RDI(QWORD), Imm(-4))))
  )
}

/** Class representing a print line widget.
  */
class PrintlnWidget extends PrintWidget {
  val name = "println"
  val format = Seq("")

  /** The name of the call instruction specific to line printing.
    */
  override val call: String = "puts"
}

/** Class representing a print boolean widget.
  */
class PrintbWidget extends PrintWidget {
  val name = "printb"
  val format = Seq("false", "true", "%.*s")

  /** The sequence of instructions for moving data specific to boolean printing.
    */
  override val mov: Seq[Instr[RealReg]] = Seq(
    Cmp(RDI(BYTE), Imm(0)),
    Jne(WidgetLabel("printb0")),
    Lea(RDX(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("printb_str0"))),
    Jmp(WidgetLabel("printb1")),
    WidgetLabel("printb0"),
    Lea(RDX(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("printb_str1"))),
    WidgetLabel("printb1"),
    Mov(RSI(DWORD), MType(MemoryBase(RDX(QWORD), Imm(-4))))
  )
}
