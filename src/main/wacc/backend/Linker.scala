package wacc.backend

import wacc.backend.Directive._
import wacc.backend.Instr._
import wacc.backend.RealReg._
import wacc.backend.Operand._
import wacc.backend.Size._

import scala.collection.mutable
import wacc.frontend.ast.Ident
import wacc.backend.GenericReg.Generic
import wacc.frontend.ast.SymbolTable

/** Context for code generation, maintaining state such as label counts and
  * required functions.
  */
class CodegenCtx() {
  private var labelCount = 0
  private var strLabelCount = 0
  private var regCount = 0

  /** Generates a new unique label.
    * @return
    *   A new label with a unique identifier.
    */
  def generateLabel(): Label[GenericReg] = {
    val label = JumpLabel[GenericReg](labelCount)
    labelCount += 1
    label
  }

  /** Generates a new unique string label.
    * @return
    *   A new label with a unique identifier for strings.
    */
  def generateStringLabel(): Label[GenericReg] = {
    val label = StringLabel[GenericReg](strLabelCount)
    strLabelCount += 1
    label
  }

  def generateReg(forcedSize: Option[Size] = None): GenericReg = {
    val reg = forcedSize match {
      case Some(x) => Generic(regCount, x)
      case None => Generic(regCount)
    }
    regCount += 1
    reg
  }

  var varLocations: mutable.Map[Ident, Dst[GenericReg]] = mutable.Map()
  var arrElemSizes: mutable.Map[Ident, Int] = mutable.Map()
  var arrLocIdent: mutable.Map[MemoryOperand[GenericReg], Ident] = mutable.Map()
  // stores the size of an element of an array
  var arrElemSize: Int = 0

  var generateFuncs: Set[FuncInstructions] = Set()

  def addFunc(func: FuncInstructions): Unit = {
    generateFuncs += func
  }

  /** Retrieves a set of all the generic registers used in the variable
    * locations.
    *
    * @return
    *   A set of GenericReg instances representing the used registers.
    */
  def getUsedRegs(st: SymbolTable): Seq[GenericReg] = {
    varLocations.flatMap {
      case (i, x: GenericReg) => Some(x)
      case _             => None
    }.toSeq
  }

  private var mustPrinti = false
  private var mustPrintb = false
  private var mustPrintc = false
  private var mustPrintp = false
  private var mustPrints = false
  private var mustPrintln = false
  private var mustReadi = false
  private var mustReadc = false

  private var mustMalloc = false
  private var mustFree = false
  private var mustErrOverflow = false
  private var mustExit = false
  private var mustErrDivZero = false
  private var mustErrBadChar = false
  private var mustErrOutOfBounds = false
  private var mustFreePair = false
  private var mustErrNull = false
  private var mustArrLoad1 = false
  private var mustArrLoad4 = false
  private var mustArrLoad8 = false
  private var mustArrStore1 = false
  private var mustArrStore4 = false
  private var mustArrStore8 = false

  /** Sets the flag indicating that the print integer function is required.
    */
  def setPrinti(): Unit = mustPrinti = true

  /** Sets the flag indicating that the print string function is required.
    */
  def setPrints(): Unit = mustPrints = true

  /** Sets the flag indicating that the print boolean function is required.
    */
  def setPrintb(): Unit = mustPrintb = true

  /** Sets the flag indicating that the print character function is required.
    */
  def setPrintc(): Unit = mustPrintc = true

  /** Sets the flag indicating that the print pointer function is required.
    */
  def setPrintp(): Unit = mustPrintp = true

  /** Sets the flag indicating that the print line function is required.
    */
  def setPrintln(): Unit = mustPrintln = true

  /** Sets the flag indicating that the read integer function is required.
    */
  def setReadi(): Unit = mustReadi = true

  /** Sets the flag indicating that the read character function is required.
    */
  def setReadc(): Unit = mustReadc = true

  /** Sets the flag indicating that the malloc function is required.
    */
  def setMalloc(): Unit = mustMalloc = true

  /** Sets the flag indicating that the free function is required.
    */
  def setFree(): Unit = mustFree = true

  /** Sets the flag indicating that the free pair function is required.
    */
  def setFreePair(): Unit = mustFreePair = true

  /** Sets the flag indicating that the error overflow function is required.
    */
  def setErrOverflow(): Unit = mustErrOverflow = true

  /** Sets the flag indicating that a division by zero error must be handled.
    */
  def setErrDivZero(): Unit = mustErrDivZero = true

  /** Sets the `mustErrBadChar` flag to true, indicating that a bad character
    * error has occurred.
    */
  def setErrBadChar(): Unit = mustErrBadChar = true

  /** Sets the error flag for out-of-bounds errors.
    */
  def setErrOutOfBounds(): Unit = mustErrOutOfBounds = true

  /** Sets the `mustErrNull` flag to true.
    */
  def setErrNull(): Unit = mustErrNull = true

  /** Sets the flag indicating that the exit function is required.
    */
  def setExit(): Unit = mustExit = true

  def setArrLoad1(): Unit = mustArrLoad1 = true

  def setArrLoad4(): Unit = mustArrLoad4 = true

  def setArrLoad8(): Unit = mustArrLoad8 = true

  def setArrStore1(): Unit = mustArrStore1 = true

  def setArrStore4(): Unit = mustArrStore4 = true

  def setArrStore8(): Unit = mustArrStore8 = true

  /** Checks if the print integer function is required.
    * @return
    *   True if the print integer function is required, false otherwise.
    */
  def getPrinti(): Boolean = mustPrinti

  /** Checks if the print string function is required.
    * @return
    *   True if the print string function is required, false otherwise.
    */
  def getPrints(): Boolean = mustPrints

  /** Checks if the print boolean function is required.
    * @return
    *   True if the print boolean function is required, false otherwise.
    */
  def getPrintb(): Boolean = mustPrintb

  /** Checks if the print character function is required.
    * @return
    *   True if the print character function is required, false otherwise.
    */
  def getPrintc(): Boolean = mustPrintc

  /** Checks if the print pointer function is required.
    * @return
    *   True if the print pointer function is required, false otherwise.
    */
  def getPrintp(): Boolean = mustPrintp

  /** Checks if the print line function is required.
    * @return
    *   True if the print line function is required, false otherwise.
    */
  def getPrintln(): Boolean = mustPrintln

  /** Checks if the read integer function is required.
    * @return
    *   True if the read integer function is required, false otherwise.
    */
  def getReadi(): Boolean = mustReadi

  /** Checks if the read character function is required.
    * @return
    *   True if the read character function is required, false otherwise.
    */
  def getReadc(): Boolean = mustReadc

  /** Checks if the malloc function is required.
    * @return
    *   True if the malloc function is required, false otherwise.
    */
  def getMalloc(): Boolean = mustMalloc

  /** Checks if the free function is required.
    * @return
    *   True if the free function is required, false otherwise.
    */
  def getFree(): Boolean = mustFree

  /** Determines if a pair must be freed.
    *
    * @return
    *   true if the pair must be freed, false otherwise.
    */
  def getFreePair(): Boolean = mustFreePair

  /** Checks if the error overflow function is required.
    * @return
    *   True if the error overflow function is required, false otherwise.
    */
  def getErrOverflow(): Boolean = mustErrOverflow

  /** Retrieves the status of the division by zero error flag.
    *
    * @return
    *   true if a division by zero error must be handled, false otherwise.
    */
  def getErrDivZero(): Boolean = mustErrDivZero

  /** Checks if there is an error due to a bad character.
    *
    * @return
    *   true if there is an error due to a bad character, false otherwise.
    */
  def getErrBadChar(): Boolean = mustErrBadChar

  /** Checks if an out-of-bounds error must be reported.
    *
    * @return
    *   true if an out-of-bounds error must be reported, false otherwise.
    */
  def getErrOutOfBounds(): Boolean = mustErrOutOfBounds

  /** Retrieves the status of the mustErrNull flag.
    *
    * @return
    *   true if the mustErrNull flag is set, false otherwise.
    */
  def getErrNull(): Boolean = mustErrNull

  /** Checks if the exit function is required.
    * @return
    *   True if the exit function is required, false otherwise.
    */
  def getExit(): Boolean = mustExit

  def getArrLoad1(): Boolean = mustArrLoad1

  def getArrLoad4(): Boolean = mustArrLoad4

  def getArrLoad8(): Boolean = mustArrLoad8

  def getArrStore1(): Boolean = mustArrStore1

  def getArrStore4(): Boolean = mustArrStore4

  def getArrStore8(): Boolean = mustArrStore8

  private var stringPool = Map[String, Label[GenericReg]]()
  private val stringStack = mutable.Stack[String]()

  /** Adds a string to the string pool if it is not already present.
    * @param str
    *   The string to add.
    * @return
    *   The label associated with the string.
    */
  def addStringToPool(str: String): Label[GenericReg] = {
    if (!stringPool.contains(str)) {
      val label = generateStringLabel()
      stringPool += (str -> label)
      stringStack.push(str)
    }
    stringPool(str)
  }

  /** Generates the string pool as a sequence of instructions.
    * @return
    *   A sequence of instructions representing the string pool.
    */
  def generateStringPool(): Seq[Instr[RealReg]] =
    stringStack.reverse.flatMap { str =>
      val label = stringPool(str)
      Seq(
        // Comment[RealReg](s"Length of ${label.toAsm}"),
        IntDir[RealReg](str.size),
        label.asInstanceOf[Label[RealReg]],
        Asciz[RealReg](str)
      )
    }.toSeq
}

sealed trait FuncInstructions
sealed trait ArrFunc extends FuncInstructions
sealed trait NeedPrints extends FuncInstructions

enum PrintFunc extends FuncInstructions {
  case Printi, Prints, Printb, Printc, Printp, Println
}

enum ReadFunc extends FuncInstructions {
  case Readi, Readc
}

enum ArrLoadFunc extends ArrFunc {
  case ArrLoad1, ArrLoad4, ArrLoad8
}

enum ArrStoreFunc extends ArrFunc {
  case ArrStore1, ArrStore4, ArrStore8
}

enum ErrFunc extends NeedPrints {
  case ErrOverflow, ErrDivZero, ErrBadChar, ErrOutOfBounds, ErrNull
}

enum MallocFunc extends NeedPrints {
  case Malloc
}

enum FreeFunc extends FuncInstructions {
  case Free, FreePair
}

enum ExitFunc extends FuncInstructions {
  case Exit
}

/** Object containing methods to generate the preamble and epilogue of the
  * assembly code.
  */
object Linker {

  /** Generates the preamble of the assembly code.
    * @param ctx
    *   The code generation context.
    * @return
    *   A sequence of instructions representing the preamble.
    */
  def preamable(using ctx: CodegenCtx): Seq[Instr[RealReg]] =
    Seq(
      IntelSyntax[RealReg]("noprefix"),
      Global[RealReg]("main"),
      Section[RealReg](".rodata")
    ) ++
      ctx.generateStringPool() :+
      Text()

  /** Generates the epilogue of the assembly code.
    * @param ctx
    *   The code generation context.
    * @return
    *   A sequence of instructions representing the epilogue.
    */
  def epilogue(using ctx: CodegenCtx): Seq[Instr[RealReg]] = {
    var instrs = Seq.empty[Instr[RealReg]]
    var allGenerateFuncs: Set[FuncInstructions] = Set()

    ctx.generateFuncs.foreach {
      case af: ArrFunc          => allGenerateFuncs += af
                                   allGenerateFuncs += ErrFunc.ErrOutOfBounds
      case np: NeedPrints       => allGenerateFuncs += np
                                   allGenerateFuncs += PrintFunc.Prints
      case fi: FuncInstructions => allGenerateFuncs += fi
    }

    allGenerateFuncs.foreach {
      case PrintFunc.Printi  => instrs ++= generatePrinti()
      case PrintFunc.Prints  => instrs ++= generatePrints()
      case PrintFunc.Printb  => instrs ++= generatePrintb()
      case PrintFunc.Printc  => instrs ++= generatePrintc()
      case PrintFunc.Printp  => instrs ++= generatePrintp()
      case PrintFunc.Println => instrs ++= generatePrintln()
      case ReadFunc.Readi    => instrs ++= generateReadi()
      case ReadFunc.Readc    => instrs ++= generateReadc()
      case ArrLoadFunc.ArrLoad1 => instrs ++= generateArrLoad1()
      case ArrLoadFunc.ArrLoad4 => instrs ++= generateArrLoad4()
      case ArrLoadFunc.ArrLoad8 => instrs ++= generateArrLoad8()
      case ArrStoreFunc.ArrStore1 => instrs ++= generateArrStore1()
      case ArrStoreFunc.ArrStore4 => instrs ++= generateArrStore4()
      case ArrStoreFunc.ArrStore8 => instrs ++= generateArrStore8()
      case ErrFunc.ErrOverflow    => instrs ++= generateErrOverflow()
      case ErrFunc.ErrDivZero     => instrs ++= generateErrDivZero()
      case ErrFunc.ErrBadChar     => instrs ++= generateErrBadChar()
      case ErrFunc.ErrOutOfBounds => instrs ++= generateErrOutOfBounds()
      case ErrFunc.ErrNull        => instrs ++= generateErrNull()
      case MallocFunc.Malloc      => instrs ++= generateMalloc()
      case FreeFunc.Free          => instrs ++= generateFree()
      case FreeFunc.FreePair      => instrs ++= generateFreePair()
      case ExitFunc.Exit          => instrs ++= generateExit()
    }

    instrs
  }

  def generatePrint(printFunc: PrintFunc): Seq[Instr[RealReg]] = printFunc match {
      case PrintFunc.Printi  => generatePrinti()
      case PrintFunc.Prints  => generatePrints()
      case PrintFunc.Printb  => generatePrintb()
      case PrintFunc.Printc  => generatePrintc()
      case PrintFunc.Printp  => generatePrintp()
      case PrintFunc.Println => generatePrintln()
  }

  def generateRead(readFunc: ReadFunc): Seq[Instr[RealReg]] = readFunc match {
      case ReadFunc.Readi => generateReadi()
      case ReadFunc.Readc => generateReadc()
  }

  def generateArrLoad(arrLoadFunc: ArrLoadFunc): Seq[Instr[RealReg]] = arrLoadFunc match {
      case ArrLoadFunc.ArrLoad1 => generateArrLoad1()
      case ArrLoadFunc.ArrLoad4 => generateArrLoad4()
      case ArrLoadFunc.ArrLoad8 => generateArrLoad8()
  }

  def generateArrStore(arrStoreFunc: ArrStoreFunc): Seq[Instr[RealReg]] = arrStoreFunc match {
      case ArrStoreFunc.ArrStore1 => generateArrStore1()
      case ArrStoreFunc.ArrStore4 => generateArrStore4()
      case ArrStoreFunc.ArrStore8 => generateArrStore8()
  }

  def generateErrFunc(errFunc: ErrFunc): Seq[Instr[RealReg]] = errFunc match {
      case ErrFunc.ErrOverflow    => generateErrOverflow()
      case ErrFunc.ErrDivZero     => generateErrDivZero()
      case ErrFunc.ErrBadChar     => generateErrBadChar()
      case ErrFunc.ErrOutOfBounds => generateErrOutOfBounds()
      case ErrFunc.ErrNull        => generateErrNull()
  }

  def generateMallocFunc(mallocFunc: MallocFunc): Seq[Instr[RealReg]] = mallocFunc match {
      case MallocFunc.Malloc => generateMalloc()
  }

  def generateFreeFunc(freeFunc: FreeFunc): Seq[Instr[RealReg]] = freeFunc match {
      case FreeFunc.Free     => generateFree()
      case FreeFunc.FreePair => generateFreePair()
  }

  def generateExitFunc(exitFunc: ExitFunc): Seq[Instr[RealReg]] = exitFunc match {
      case ExitFunc.Exit => generateExit()
  }

  /** Generates the print integer function.
    * @return
    *   A sequence of instructions for the print integer function.
    */
  def generatePrinti(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(2),
    WidgetLabel("printi_str0"),
    Asciz("%d"),
    Text(),
    BuiltinLabel("printi"),
    Push(RBP(QWORD)),
    Mov(RBP(QWORD), RSP(QWORD)),
    And(RSP(QWORD), Imm(-16)),
    Mov(RSI(DWORD), RDI(DWORD)),
    Lea(RDI(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("printi_str0"))),
    Mov(RAX(BYTE), Imm(0)),
    Call(PltLabel("printf")),
    Mov(RDI(QWORD), Imm(0)),
    Call(PltLabel("fflush")),
    Mov(RSP(QWORD), RBP(QWORD)),
    Pop(RBP(QWORD)),
    Ret()
  )

  /** Generates the print character function.
    * @return
    *   A sequence of instructions for the print character function.
    */
  def generatePrintc(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(2),
    WidgetLabel("printc_str0"),
    Asciz("%c"),
    Text(),
    BuiltinLabel("printc"),
    Push(RBP(QWORD)),
    Mov(RBP(QWORD), RSP(QWORD)),
    And(RSP(QWORD), Imm(-16)),
    Mov(RSI(BYTE), RDI(BYTE)),
    Lea(RDI(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("printc_str0"))),
    Mov(RAX(BYTE), Imm(0)),
    Call(PltLabel("printf")),
    Mov(RDI(QWORD), Imm(0)),
    Call(PltLabel("fflush")),
    Mov(RSP(QWORD), RBP(QWORD)),
    Pop(RBP(QWORD)),
    Ret()
  )

  /** Generates the print boolean function.
    * @return
    *   A sequence of instructions for the print boolean function.
    */
  def generatePrintb(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(5),
    WidgetLabel("printb_str0"),
    Asciz("false"),
    IntDir(4),
    WidgetLabel("printb_str1"),
    Asciz("true"),
    IntDir(4),
    WidgetLabel("printb_str2"),
    Asciz("%.*s"),
    Text(),
    BuiltinLabel("printb"),
    Push(RBP(QWORD)),
    Mov(RBP(QWORD), RSP(QWORD)),
    And(RSP(QWORD), Imm(-16)),
    Cmp(RDI(BYTE), Imm(0)),
    Jne(WidgetLabel("printb0")),
    Lea(RDX(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("printb_str0"))),
    Jmp(WidgetLabel("printb1")),
    WidgetLabel("printb0"),
    Lea(RDX(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("printb_str1"))),
    WidgetLabel("printb1"),
    Mov(RSI(DWORD), MType(MemoryBase(RDX(QWORD), Imm(-4)))),
    Lea(RDI(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("printb_str2"))),
    Mov(RAX(BYTE), Imm(0)),
    Call(PltLabel("printf")),
    Mov(RDI(QWORD), Imm(0)),
    Call(PltLabel("fflush")),
    Mov(RSP(QWORD), RBP(QWORD)),
    Pop(RBP(QWORD)),
    Ret()
  )

  /** Generates the print string function.
    * @return
    *   A sequence of instructions for the print string function.
    */
  def generatePrints(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(4),
    WidgetLabel("prints_str0"),
    Asciz("%.*s"),
    Text(),
    BuiltinLabel("prints"),
    Push(RBP(QWORD)),
    Mov(RBP(QWORD), RSP(QWORD)),
    And(RSP(QWORD), Imm(-16)),
    Mov(RDX(QWORD), RDI(QWORD)),
    Mov(RSI(DWORD), MType(MemoryBase(RDI(QWORD), Imm(-4)))),
    Lea(RDI(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("prints_str0"))),
    Mov(RAX(BYTE), Imm(0)),
    Call(PltLabel("printf")),
    Mov(RDI(QWORD), Imm(0)),
    Call(PltLabel("fflush")),
    Mov(RSP(QWORD), RBP(QWORD)),
    Pop(RBP(QWORD)),
    Ret()
  )

  /** Generates the print pointer function.
    * @return
    *   A sequence of instructions for the print pointer function.
    */
  def generatePrintp(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(2),
    WidgetLabel("printp_str0"),
    Asciz("%p"),
    Text(),
    BuiltinLabel("printp"),
    Push(RBP(QWORD)),
    Mov(RBP(QWORD), RSP(QWORD)),
    And(RSP(QWORD), Imm(-16)),
    Mov(RSI(QWORD), RDI(QWORD)),
    Lea(RDI(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("printp_str0"))),
    Mov(RAX(BYTE), Imm(0)),
    Call(PltLabel("printf")),
    Mov(RDI(QWORD), Imm(0)),
    Call(PltLabel("fflush")),
    Mov(RSP(QWORD), RBP(QWORD)),
    Pop(RBP(QWORD)),
    Ret()
  )

  /** Generates the print line function.
    * @return
    *   A sequence of instructions for the print line function.
    */
  def generatePrintln(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(0),
    WidgetLabel("println_str0"),
    Asciz(""),
    Text(),
    BuiltinLabel("println"),
    Push(RBP(QWORD)),
    Mov(RBP(QWORD), RSP(QWORD)),
    And(RSP(QWORD), Imm(-16)),
    Lea(RDI(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("println_str0"))),
    Call(PltLabel("puts")),
    Mov(RDI(QWORD), Imm(0)),
    Call(PltLabel("fflush")),
    Mov(RSP(QWORD), RBP(QWORD)),
    Pop(RBP(QWORD)),
    Ret()
  )

  /** Generates the read integer function.
    * @return
    *   A sequence of instructions for the read integer function.
    */
  def generateReadi(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(2),
    WidgetLabel("readi_str0"),
    Asciz("%d"),
    Text(),
    BuiltinLabel("readi"),
    Push(RBP(QWORD)),
    Mov(RBP(QWORD), RSP(QWORD)),
    And(RSP(QWORD), Imm(-16)),
    Sub(RSP(QWORD), Imm(16)),
    Mov(MType(MemoryBase(RSP(QWORD))), RDI(DWORD)),
    Lea(RSI(QWORD), MType(MemoryBase(RSP(QWORD)))),
    Lea(RDI(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("readi_str0"))),
    Mov(RAX(BYTE), Imm(0)),
    Call(PltLabel("scanf")),
    Mov(RAX(DWORD), MType(MemoryBase(RSP(QWORD)))),
    Add(RSP(QWORD), Imm(16)),
    Mov(RSP(QWORD), RBP(QWORD)),
    Pop(RBP(QWORD)),
    Ret()
  )

  /** Generates the read character function.
    * @return
    *   A sequence of instructions for the read character function.
    */
  def generateReadc(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(3),
    WidgetLabel("readc_str0"),
    Asciz(" %c"),
    Text(),
    BuiltinLabel("readc"),
    Push(RBP(QWORD)),
    Mov(RBP(QWORD), RSP(QWORD)),
    And(RSP(QWORD), Imm(-16)),
    Sub(RSP(QWORD), Imm(16)),
    Mov(MType(MemoryBase(RSP(QWORD))), RDI(BYTE)),
    Lea(RSI(QWORD), MType(MemoryBase(RSP(QWORD)))),
    Lea(RDI(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("readc_str0"))),
    Mov(RAX(BYTE), Imm(0)),
    Call(PltLabel("scanf")),
    Mov(RAX(BYTE), MType(MemoryBase(RSP(QWORD)))),
    Add(RSP(QWORD), Imm(16)),
    Mov(RSP(QWORD), RBP(QWORD)),
    Pop(RBP(QWORD)),
    Ret()
  )

  /** Generates the malloc function.
    * @return
    *   A sequence of instructions for the malloc function.
    */
  def generateMalloc(): Seq[Instr[RealReg]] = Seq(
    BuiltinLabel("malloc"),
    Push(RBP(QWORD)),
    Mov(RBP(QWORD), RSP(QWORD)),
    And(RSP(QWORD), Imm(-16)),
    Call(PltLabel("malloc")),
    Cmp(RAX(QWORD), Imm(0)),
    Je(BuiltinLabel("errOutOfMemory")),
    Mov(RSP(QWORD), RBP(QWORD)),
    Pop(RBP(QWORD)),
    Ret(),
    Section(".rodata"),
    IntDir(27),
    WidgetLabel("errOutOfMemory_str0"),
    Asciz("fatal error: out of memory\\n"),
    Text(),
    BuiltinLabel("errOutOfMemory"),
    And(RSP(QWORD), Imm(-16)),
    Lea(RDI(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("errOutOfMemory_str0"))),
    Call(BuiltinLabel("prints")),
    Mov(RDI(BYTE), Imm(-1)),
    Call(PltLabel("exit"))
  )

  /** Generates the free function.
    * @return
    *   A sequence of instructions for the free function.
    */
  def generateFree(): Seq[Instr[RealReg]] = Seq(
    BuiltinLabel("free"),
    Push(RBP(QWORD)),
    Mov(RBP(QWORD), RSP(QWORD)),
    And(RSP(QWORD), Imm(-16)),
    Call(PltLabel("free")),
    Mov(RSP(QWORD), RBP(QWORD)),
    Pop(RBP(QWORD)),
    Ret()
  )

  /**
   * Generates a sequence of assembly instructions to free a pair.
   *
   * This method creates a sequence of instructions that:
   * 1. Labels the start of the free pair routine.
   * 2. Pushes the base pointer onto the stack.
   * 3. Moves the stack pointer to the base pointer.
   * 4. Aligns the stack pointer to a 16-byte boundary.
   * 5. Compares the value in the RDI register to 0.
   * 6. Jumps to an error label if the value in RDI is 0.
   * 7. Calls the `free` function from the PLT (Procedure Linkage Table).
   * 8. Restores the stack pointer from the base pointer.
   * 9. Pops the base pointer from the stack.
   * 10. Returns from the routine.
   *
   * @return A sequence of `Instr[RealReg]` representing the free pair routine.
   */
  def generateFreePair(): Seq[Instr[RealReg]] = Seq(
    BuiltinLabel("freepair"),
    Push(RBP(QWORD)),
    Mov(RBP(QWORD), RSP(QWORD)),
    And(RSP(QWORD), Imm(-16)),
    Cmp(RDI(QWORD), Imm(0)),
    Je(BuiltinLabel("errNull")),
    Call(PltLabel("free")),
    Mov(RSP(QWORD), RBP(QWORD)),
    Pop(RBP(QWORD)),
    Ret()
  )

  /**
   * Generates a sequence of assembly instructions to handle a null pointer dereference or free error.
   *
   * This method creates a sequence of instructions that:
   * 1. Defines a read-only data section containing an error message string.
   * 2. Aligns the stack pointer to a 16-byte boundary.
   * 3. Loads the address of the error message string into the RDI register.
   * 4. Calls a function to print the error message.
   * 5. Sets the exit code to -1.
   * 6. Calls the exit function to terminate the program.
   *
   * @return A sequence of assembly instructions to handle the null pointer error.
   */
  def generateErrNull(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(45),
    WidgetLabel("errNull_str0"),
    Asciz("fatal error: null pair dereferenced or freed\\n"),
    Text(),
    BuiltinLabel("errNull"),
    And(RSP(QWORD), Imm(-16)),
    Lea(RDI(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("errNull_str0"))),
    Call(BuiltinLabel("prints")),
    Mov(RDI(BYTE), Imm(-1)),
    Call(PltLabel("exit"))
  )

  /** Generates the error overflow function.
    * @return
    *   A sequence of instructions for the error overflow function.
    */
  def generateErrOverflow(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(52),
    WidgetLabel("errOverflow_str0"),
    Asciz("fatal error: integer overflow or underflow occurred\\n"),
    Text(),
    BuiltinLabel("errOverflow"),
    And(RSP(QWORD), Imm(-16)),
    Lea(RDI(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("errOverflow_str0"))),
    Call(BuiltinLabel("prints")),
    Mov(RDI(BYTE), Imm(-1)),
    Call(PltLabel("exit"))
  )

  /** Generates the exit function.
    * @return
    *   A sequence of instructions for the exit function.
    */
  def generateExit(): Seq[Instr[RealReg]] = Seq(
    BuiltinLabel("exit"),
    Push(RBP(QWORD)),
    Mov(RBP(QWORD), RSP(QWORD)),
    And(RSP(QWORD), Imm(-16)),
    Call(PltLabel("exit")),
    Mov(RSP(QWORD), RBP(QWORD)),
    Pop(RBP(QWORD)),
    Ret()
  )

  /** Generates the error division by zero function.
    * @return
    *   A sequence of instructions for the error division by zero function.
    */
  def generateErrDivZero(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(40),
    WidgetLabel("errDivZero_str0"),
    Asciz("fatal error: division or modulo by zero\\n"),
    Text(),
    BuiltinLabel("errDivZero"),
    And(RSP(QWORD), Imm(-16)),
    Lea(RDI(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("errDivZero_str0"))),
    Call(BuiltinLabel("prints")),
    Mov(RDI(BYTE), Imm(-1)),
    Call(PltLabel("exit"))
  )

  /**
   * Generates a sequence of assembly instructions to handle the error case
   * where an integer is not an ASCII character (0-127).
   *
   * @return A sequence of `Instr[RealReg]` representing the assembly instructions.
   *
   * The generated instructions include:
   * - Defining a read-only data section with an error message string.
   * - Defining a text section with the error handling code.
   * - Aligning the stack pointer.
   * - Loading the error message address into the RDI register.
   * - Calling the `_prints` function to print the error message.
   * - Setting the RDI register to -1.
   * - Calling the `exit` function to terminate the program.
   */
  def generateErrBadChar(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(50),
    WidgetLabel("errBadChar_str0"),
    Asciz("fatal error: int %d is not ascii character 0-127\\n"),
    Text(),
    BuiltinLabel("errBadChar"),
    And(RSP(QWORD), Imm(-16)),
    Lea(RDI(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("errBadChar_str0"))),
    Call(BuiltinLabel("prints")),
    Mov(RDI(BYTE), Imm(-1)),
    Call(PltLabel("exit"))
  )

  /**
   * Generates a sequence of assembly instructions to handle an "array index out of bounds" error.
   *
   * This method creates a sequence of instructions that:
   * 1. Defines a read-only data section containing the error message.
   * 2. Aligns the stack pointer to a 16-byte boundary.
   * 3. Loads the address of the error message into the RDI register.
   * 4. Calls a function to print the error message.
   * 5. Sets the exit code to -1.
   * 6. Calls the exit function to terminate the program.
   *
   * @return A sequence of assembly instructions to handle the error.
   */
  def generateErrOutOfBounds(): Seq[Instr[RealReg]] = Seq(
    Section(".rodata"),
    IntDir(42),
    WidgetLabel("errOutOfBounds_str0"),
    Asciz("fatal error: array index %d out of bounds\\n"),
    Text(),
    BuiltinLabel("errOutOfBounds"),
    And(RSP(QWORD), Imm(-16)),
    Lea(RDI(QWORD), MemoryBase(RIP(QWORD), WidgetLabel("errOutOfBounds_str0"))),
    Call(BuiltinLabel("prints")),
    Mov(RDI(BYTE), Imm(-1)),
    Call(PltLabel("exit"))
  )

  /**
   * Generates a sequence of assembly instructions for loading an element from an array.
   *
   * The generated instructions perform the following steps:
   * 1. Label the start of the array load sequence.
   * 2. Push the value of the RBX register onto the stack.
   * 3. Test if the value in R10 (DWORD) is zero.
   * 4. Conditionally move the value in R10 (QWORD) to RSI if the previous test was less than zero.
   * 5. Jump to the "_errOutOfBounds" label if the value in R10 is less than zero.
   * 6. Move the value at the memory address (R9 - 4) to RBX (DWORD).
   * 7. Compare the value in R10 (DWORD) with the value in RBX (DWORD).
   * 8. Conditionally move the value in R10 (QWORD) to RSI if the previous comparison was greater than or equal.
   * 9. Jump to the "_errOutOfBounds" label if the value in R10 is greater than or equal to the value in RBX.
   * 10. Move the byte at the memory address (R9 + R10) to R9 (BYTE).
   * 11. Pop the value from the stack into RBX (QWORD).
   * 12. Return from the function.
   *
   * @return A sequence of assembly instructions for loading an element from an array.
   */
  def generateArrLoad1(): Seq[Instr[RealReg]] = Seq(
    BuiltinLabel("arrLoad1"),
    Push(RBX(QWORD)),
    Test(R10(DWORD), R10(DWORD)),
    CMovl(RSI(QWORD), R10(QWORD)),
    Jl(BuiltinLabel("errOutOfBounds")),
    Mov(RBX(DWORD), MemoryBase(R9(QWORD), Imm(-4))),
    Cmp(R10(DWORD), RBX(DWORD)),
    CMovGe(RSI(QWORD), R10(QWORD)),
    Jge(BuiltinLabel("errOutOfBounds")),
    Mov(R9(BYTE), MemoryBaseIndex(R9(QWORD), R10(QWORD), Imm(1))),
    Pop(RBX(QWORD)),
    Ret()
  )

  /**
   * Generates a sequence of assembly instructions for loading a 4-byte element from an array.
   *
   * The generated instructions perform the following operations:
   * - Define a label `_arrLoad4`.
   * - Push the value of the RBX register onto the stack.
   * - Test the value in the R10 register.
   * - Conditionally move the value in R10 to RSI if the sign flag is set.
   * - Jump to the `_errOutOfBounds` label if the value in R10 is less than zero.
   * - Move the value at the memory address (R9 - 4) into RBX.
   * - Compare the value in R10 with the value in RBX.
   * - Conditionally move the value in R10 to RSI if the comparison is greater than or equal.
   * - Jump to the `_errOutOfBounds` label if the value in R10 is greater than or equal to the value in RBX.
   * - Move the value at the memory address (R9 + R10 * 4) into R9.
   * - Pop the value from the stack into RBX.
   * - Return from the function.
   *
   * @return A sequence of assembly instructions for loading a 4-byte element from an array.
   */
  def generateArrLoad4(): Seq[Instr[RealReg]] = Seq(
    BuiltinLabel("arrLoad4"),
    Push(RBX(QWORD)),
    Test(R10(DWORD), R10(DWORD)),
    CMovl(RSI(QWORD), R10(QWORD)),
    Jl(BuiltinLabel("errOutOfBounds")),
    Mov(RBX(DWORD), MemoryBase(R9(QWORD), Imm(-4))),
    Cmp(R10(DWORD), RBX(DWORD)),
    CMovGe(RSI(QWORD), R10(QWORD)),
    Jge(BuiltinLabel("errOutOfBounds")),
    Mov(R9(DWORD), MemoryBaseIndex(R9(QWORD), R10(QWORD), Imm(4))),
    Pop(RBX(QWORD)),
    Ret()
  )

  /**
   * Generates a sequence of assembly instructions for loading an 8-byte element from an array.
   *
   * The generated instructions perform the following steps:
   * 1. Label the start of the function as `_arrLoad8`.
   * 2. Push the value of the RBX register onto the stack.
   * 3. Test if the value in R10 (DWORD) is zero.
   * 4. Conditionally move the value in R10 (QWORD) to RSI (QWORD) if the result of the test is less than zero.
   * 5. Jump to the `_errOutOfBounds` label if the result of the test is less than zero.
   * 6. Move the value at the memory address (R9 - 4) to RBX (DWORD).
   * 7. Compare the value in R10 (DWORD) with the value in RBX (DWORD).
   * 8. Conditionally move the value in R10 (QWORD) to RSI (QWORD) if the comparison result is greater than or equal.
   * 9. Jump to the `_errOutOfBounds` label if the comparison result is greater than or equal.
   * 10. Move the value at the memory address (R9 + R10 * 8) to R9 (QWORD).
   * 11. Pop the value from the stack into the RBX register.
   * 12. Return from the function.
   *
   * @return A sequence of assembly instructions for loading an 8-byte element from an array.
   */
  def generateArrLoad8(): Seq[Instr[RealReg]] = Seq(
    BuiltinLabel("arrLoad8"),
    Push(RBX(QWORD)),
    Test(R10(DWORD), R10(DWORD)),
    CMovl(RSI(QWORD), R10(QWORD)),
    Jl(BuiltinLabel("errOutOfBounds")),
    Mov(RBX(DWORD), MemoryBase(R9(QWORD), Imm(-4))),
    Cmp(R10(DWORD), RBX(DWORD)),
    CMovGe(RSI(QWORD), R10(QWORD)),
    Jge(BuiltinLabel("errOutOfBounds")),
    Mov(R9(QWORD), MemoryBaseIndex(R9(QWORD), R10(QWORD), Imm(8))),
    Pop(RBX(QWORD)),
    Ret()
  )

  /**
   * Generates a sequence of assembly instructions for storing a value in an array.
   * 
   * The generated instructions perform the following steps:
   * 1. Label the start of the function as "_arrStore1".
   * 2. Push the value of the RBX register onto the stack.
   * 3. Test the value in the R10 register.
   * 4. Conditionally move the value from RSI to R10 if the value in R10 is less than zero.
   * 5. Jump to the "_errOutOfBounds" label if the value in R10 is less than zero.
   * 6. Move the value from the memory address (R9 - 4) to RBX.
   * 7. Compare the value in R10 with the value in RBX.
   * 8. Conditionally move the value from RSI to R10 if the value in R10 is greater than or equal to the value in RBX.
   * 9. Jump to the "_errOutOfBounds" label if the value in R10 is greater than or equal to the value in RBX.
   * 10. Move the value in RAX to the memory address (R9 + R10).
   * 11. Pop the value from the stack into the RBX register.
   * 12. Return from the function.
   * 
   * @return A sequence of assembly instructions for storing a value in an array.
   */
  def generateArrStore1(): Seq[Instr[RealReg]] = Seq(
    BuiltinLabel("arrStore1"),
    Push(RBX(QWORD)),
    Test(R10(DWORD), R10(DWORD)),
    CMovl(RSI(QWORD), R10(QWORD)),
    Jl(BuiltinLabel("errOutOfBounds")),
    Mov(RBX(DWORD), MemoryBase(R9(QWORD), Imm(-4))),
    Cmp(R10(DWORD), RBX(DWORD)),
    CMovGe(RSI(QWORD), R10(QWORD)),
    Jge(BuiltinLabel("errOutOfBounds")),
    Mov(MemoryBaseIndex(R9(QWORD), R10(QWORD), Imm(1)), RAX(BYTE)),
    Pop(RBX(QWORD)),
    Ret()
  )

  def generateArrStore4(): Seq[Instr[RealReg]] = Seq(
    BuiltinLabel("arrStore4"),
    Push(RBX(QWORD)),
    Test(R10(DWORD), R10(DWORD)),
    CMovl(RSI(QWORD), R10(QWORD)),
    Jl(BuiltinLabel("errOutOfBounds")),
    Mov(RBX(DWORD), MemoryBase(R9(QWORD), Imm(-4))),
    Cmp(R10(DWORD), RBX(DWORD)),
    CMovGe(RSI(QWORD), R10(QWORD)),
    Jge(BuiltinLabel("errOutOfBounds")),
    Mov(MemoryBaseIndex(R9(QWORD), R10(QWORD), Imm(4)), RAX(DWORD)),
    Pop(RBX(QWORD)),
    Ret()
  )

  /**
   * Generates a sequence of assembly instructions for storing a 4-byte value in an array.
   *
   * The generated instructions perform the following steps:
   * 1. Label the start of the function as "_arrStore4".
   * 2. Push the value of the RBX register onto the stack.
   * 3. Test if the value in R10 (DWORD) is zero.
   * 4. Conditionally move the value in RSI (QWORD) to R10 (QWORD) if the result of the test is less than zero.
   * 5. Jump to the "_errOutOfBounds" label if the value in R10 is less than zero.
   * 6. Move the value at the memory address (R9 - 4) into RBX (DWORD).
   * 7. Compare the value in R10 (DWORD) with the value in RBX (DWORD).
   * 8. Conditionally move the value in RSI (QWORD) to R10 (QWORD) if the comparison result is greater than or equal.
   * 9. Jump to the "_errOutOfBounds" label if the value in R10 is greater than or equal to the value in RBX.
   * 10. Move the value in RAX (DWORD) to the memory address calculated by R9 + (R10 * 4).
   * 11. Pop the value from the stack into RBX (QWORD).
   * 12. Return from the function.
   *
   * @return A sequence of assembly instructions for storing a 4-byte value in an array.
   */
  def generateArrStore8(): Seq[Instr[RealReg]] = Seq(
    BuiltinLabel("arrStore8"),
    Push(RBX(QWORD)),
    Test(R10(DWORD), R10(DWORD)),
    CMovl(RSI(QWORD), R10(QWORD)),
    Jl(BuiltinLabel("errOutOfBounds")),
    Mov(RBX(DWORD), MemoryBase(R9(QWORD), Imm(-4))),
    Cmp(R10(DWORD), RBX(DWORD)),
    CMovGe(RSI(QWORD), R10(QWORD)),
    Jge(BuiltinLabel("errOutOfBounds")),
    Mov(MemoryBaseIndex(R9(QWORD), R10(QWORD), Imm(8)), RAX(QWORD)),
    Pop(RBX(QWORD)),
    Ret()
  )
}
