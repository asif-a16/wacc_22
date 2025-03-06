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
import wacc.backend.widget._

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
      case None    => Generic(regCount)
    }
    regCount += 1
    reg
  }

  var varLocations: mutable.Map[Ident, Dst[GenericReg]] = mutable.Map()
  var arrElemSizes: mutable.Map[Ident, Int] = mutable.Map()
  var arrLocIdent: mutable.Map[MemoryOperand[GenericReg], Ident] = mutable.Map()
  // stores the size of an element of an array
  var arrElemSize: Size = DWORD

  var pairElemSizeFst: Size = QWORD
  var pairElemSizeSnd: Size = QWORD

  var widgets: Set[Widget] = Set()

  def addWidget(widget: Widget): String = {
    widgets += widget
    return widget.name
  }

  def collectAllWidgets(): Seq[Widget] = {
    def helper(queue: Seq[Widget], visited: Set[Widget]): Set[Widget] =
      queue match {
        case Seq()                                  => visited
        case head +: tail if visited.contains(head) => helper(tail, visited)
        case head +: tail =>
          helper(tail ++ head.dependencies, visited + head)
      }

    helper(widgets.toSeq, Set.empty).toSeq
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
      case _                  => None
    }.toSeq
  }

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
    ctx.collectAllWidgets().flatMap(_.generate())
  }
}
