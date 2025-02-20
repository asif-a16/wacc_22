package wacc.backend

import wacc.backend.Directive._
import wacc.backend.Instr._
import wacc.backend.RealReg._
import wacc.backend.Operand._

import scala.collection.mutable
import wacc.frontend.ast.Ident

class CodegenCtx() {
  private var labelCount = 0
  def generateLabel(): Label[GenericReg] = {
    val label = Label[GenericReg](s".L$labelCount")
    labelCount += 1
    label
  }

  var varLocations: mutable.Map[Ident, Dst[GenericReg]] = mutable.Map()

  private var mustPrinti = false
  private var mustPrintb = false
  private var mustPrintc = false
  private var mustPrints = false
  private var mustPrintln = false
  private var mustReadi = false
  private var mustReadc = false

  private var mustMalloc = false
  private var mustErrOverflow = false
  private var mustExit = false

  def setPrinti(): Unit = mustPrinti = true
  def setPrints(): Unit = mustPrints = true
  def setPrintb(): Unit = mustPrintb = true
  def setPrintc(): Unit = mustPrintc = true
  def setPrintln(): Unit = mustPrintln = true
  def setReadi(): Unit = mustReadi = true
  def setReadc(): Unit = mustReadc = true
  def setMalloc(): Unit = mustMalloc = true
  def setErrOverflow(): Unit = mustErrOverflow = true
  def setExit(): Unit = mustExit = true

  def getPrinti(): Boolean = mustPrinti
  def getPrints(): Boolean = mustPrints
  def getPrintb(): Boolean = mustPrintb
  def getPrintc(): Boolean = mustPrintc
  def getPrintln(): Boolean = mustPrintln
  def getReadi(): Boolean = mustReadi
  def getReadc(): Boolean = mustReadc
  def getMalloc(): Boolean = mustMalloc
  def getErrOverflow(): Boolean = mustErrOverflow
  def getExit(): Boolean = mustExit

  private var stringPool = Map[String, Label[GenericReg]]()
  def addStringToPool(str: String): Label[GenericReg] = {
    if (!stringPool.contains(str)) {
      val label = generateLabel()
      stringPool += (str -> label)
    }
    stringPool(str)
  }

  def generateStringPool(): Seq[Instr[RealReg]] =
    stringPool.flatMap { case (str, label) =>
      Seq(
        IntDir[RealReg](str.size),
        label.asInstanceOf[Label[RealReg]],
        Asciz[RealReg](str)
      )
    }.toSeq
}

object Linker {
  def preamable(using ctx: CodegenCtx): Seq[Instr[RealReg]] =
    Seq(
      IntelSyntax[RealReg]("noprefix"),
      Global[RealReg]("main"),
      Section[RealReg](".rodata")
    ) ++
      ctx.generateStringPool() ++
      Seq(Text(), Label("main"))

  def epilogue(using ctx: CodegenCtx): Seq[Instr[RealReg]] = {
    var instrs = Seq.empty[Instr[RealReg]]
    if (ctx.getPrinti()) instrs = instrs ++ generatePrinti()
    if (ctx.getPrints() || ctx.getMalloc()) instrs = instrs ++ generatePrints()
    if (ctx.getPrintb()) instrs = instrs ++ generatePrintb()
    if (ctx.getPrintc()) instrs = instrs ++ generatePrintc()
    if (ctx.getPrintln()) instrs = instrs ++ generatePrintln()
    if (ctx.getReadi()) instrs = instrs ++ generateReadi()
    if (ctx.getReadc()) instrs = instrs ++ generateReadc()
    if (ctx.getMalloc()) instrs = instrs ++ generateMalloc()
    if (ctx.getErrOverflow()) instrs = instrs ++ generateErrOverflow()
    if (ctx.getExit()) instrs = instrs ++ generateExit()
    instrs
  }

  def generatePrinti(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(2),
    Label(".L._printi_str0"),
    Asciz("%d"),
    Text(),
    Label("_printi"),
    Push(RBP),
    Mov(RBP, RSP),
    And(RSP, Imm(-16)),
    Mov(ESI, EDI),
    Lea(RDI, MemoryBase(RIP, Label(".L._printi_str0"))),
    Mov(AL, Imm(0)),
    Call("printf@plt"),
    Mov(RDI, Imm(0)),
    Call("fflush@plt"),
    Mov(RSP, RBP),
    Pop(RBP),
    Ret()
  )

  def generatePrintc(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(2),
    Label(".L._printc_str0"),
    Asciz("%c"),
    Text(),
    Label("_printc"),
    Push(RBP),
    Mov(RBP, RSP),
    And(RSP, Imm(-16)),
    Mov(SIL, DIL),
    Lea(RDI, MemoryBase(RIP, Label(".L._printc_str0"))),
    Mov(AL, Imm(0)),
    Call("printf@plt"),
    Mov(RDI, Imm(0)),
    Call("fflush@plt"),
    Mov(RSP, RBP),
    Pop(RBP),
    Ret()
  )

  def generatePrintb(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(5),
    Label(".L._printb_str0"),
    Asciz("false"),
    IntDir(4),
    Label(".L._printb_str1"),
    Asciz("true"),
    IntDir(4),
    Label(".L._printb_str2"),
    Asciz("%.*s"),
    Text(),
    Label("_printb"),
    Push(RBP),
    Mov(RBP, RSP),
    And(RSP, Imm(-16)),
    Cmp(DIL, Imm(0)),
    Jne(Label(".L._printb0")),
    Lea(RDX, MemoryBase(RIP, Label(".L._printb_str0"))),
    Jmp(Label(".L._printb1")),
    Label(".L._printb0"),
    Lea(RDX, MemoryBase(RIP, Label(".L._printb_str1"))),
    Label(".L._printb1"),
    Mov(ESI, MType("dword ptr", MemoryBase(RDX, Imm(-4)))),
    Lea(RDI, MemoryBase(RIP, Label(".L._printb_str2"))),
    Mov(AL, Imm(0)),
    Call("printf@plt"),
    Mov(RDI, Imm(0)),
    Call("fflush@plt"),
    Mov(RSP, RBP),
    Pop(RBP),
    Ret()
  )

  def generatePrints(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(4),
    Label(".L._prints_str0"),
    Asciz("%.*s"),
    Text(),
    Label("_prints"),
    Push(RBP),
    Mov(RBP, RSP),
    And(RSP, Imm(-16)),
    Mov(RDX, RDI),
    Mov(ESI, MType("dword ptr", MemoryBase(RDI, Imm(-4)))),
    Lea(RDI, MemoryBase(RIP, Label(".L._prints_str0"))),
    Mov(AL, Imm(0)),
    Call("printf@plt"),
    Mov(RDI, Imm(0)),
    Call("fflush@plt"),
    Mov(RSP, RBP),
    Pop(RBP),
    Ret()
  )

  def generatePrintln(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    Label(".L._println_str0"),
    Asciz(""),
    Text(),
    Label("_println"),
    Push(RBP),
    Mov(RBP, RSP),
    And(RSP, Imm(-16)),
    Lea(RDI, MemoryBase(RIP, Label(".L._println_str0"))),
    Call("puts@plt"),
    Mov(RDI, Imm(0)),
    Call("fflush@plt"),
    Mov(RSP, RBP),
    Pop(RBP),
    Ret()
  )

  def generateReadi(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(2),
    Label(".L._readi_str0"),
    Asciz("%d"),
    Text(),
    Label("_readi"),
    Push(RBP),
    Mov(RBP, RSP),
    And(RSP, Imm(-16)),
    Sub(RSP, Imm(16)),
    Mov(MType("dword ptr", MemoryBase(RSP)), EDI),
    Lea(RSI, MType("qword ptr", MemoryBase(RSP))),
    Lea(RDI, MemoryBase(RIP, Label(".L._readi_str0"))),
    Mov(AL, Imm(0)),
    Call("scanf@plt"),
    Mov(EAX, MType("dword ptr", MemoryBase(RSP))),
    Add(RSP, Imm(16)),
    Mov(RSP, RBP),
    Pop(RBP),
    Ret()
  )

  def generateReadc(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(3),
    Label(".L._readc_str0"),
    Asciz(" %c"),
    Text(),
    Label("_readc"),
    Push(RBP),
    Mov(RBP, RSP),
    And(RSP, Imm(-16)),
    Sub(RSP, Imm(16)),
    Mov(MType("byte ptr", MemoryBase(RSP)), DIL),
    Lea(RSI, MType("qword ptr", MemoryBase(RSP))),
    Lea(RDI, MemoryBase(RIP, Label(".L._readc_str0"))),
    Mov(AL, Imm(0)),
    Call("scanf@plt"),
    Mov(AL, MType("byte ptr", MemoryBase(RSP))),
    Add(RSP, Imm(16)),
    Mov(RSP, RBP),
    Pop(RBP),
    Ret()
  )

  def generateMalloc(): Seq[Instr[RealReg]] = Seq(
    Label("_malloc"),
    Push(RBP),
    Mov(RBP, RSP),
    And(RSP, Imm(-16)),
    Call("malloc@plt"),
    Cmp(RAX, Imm(0)),
    Je(Label("_errOutOfMemory")),
    Mov(RSP, RBP),
    Pop(RBP),
    Ret(),
    Section(".rodata"),
    IntDir(27),
    Label(".L._errOutOfMemory_str0"),
    Asciz("fatal error: out of memory\\n"),
    Text(),
    Label("_errOutOfMemory"),
    And(RSP, Imm(-16)),
    Lea(RDI, MemoryBase(RIP, Label(".L._errOutOfMemory_str0"))),
    Call(Label("_prints")),
    Mov(DIL, Imm(-1)),
    Call("exit@plt")
  )

  def generateErrOverflow(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(52),
    Label(".L._errOverflow_str0"),
    Asciz("fatal error: integer overflow or underflow occured\\n"),
    Text(),
    Label("_errOverflow"),
    And(RSP, Imm(-16)),
    Lea(RDI, MemoryBase(RIP, Label(".L._errOverflow_str0"))),
    Call(Label("_prints")),
    Mov(DIL, Imm(-1)),
    Call("exit@plt")
  )

  def generateExit(): Seq[Instr[RealReg]] = Seq(
    Label("_exit"),
    Push(RBP),
    Mov(RBP, RSP),
    And(RSP, Imm(-16)),
    Call("exit@plt"),
    Mov(RSP, RBP),
    Pop(RBP),
    Ret()
  )
}
