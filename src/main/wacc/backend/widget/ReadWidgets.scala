package wacc.backend.widget

import wacc.backend.Instr
import wacc.backend.Instr._
import wacc.backend.RealReg
import wacc.backend.RealReg._
import wacc.backend.Size
import wacc.backend.Size._
import wacc.backend.Directive._
import wacc.backend.Operand._


abstract case class ReadWidget(override val name: String, val format: String, val size: Size) extends Widget {

  private val label = s"${name}_str0"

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
}

class ReadiWidget extends ReadWidget("readi", "%d", DWORD)

class ReadcWidget extends ReadWidget("readc", " %c", BYTE)