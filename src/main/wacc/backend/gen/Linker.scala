package wacc.backend.gen

import wacc.backend._
import wacc.backend.Directive._
import wacc.backend.Instr._
import wacc.backend.Size._
import wacc.backend.GenericReg.Generic
import wacc.backend.widget._

import wacc.frontend.ast.Ident
import wacc.frontend.ast.SymbolTable

import scala.collection.mutable

/** A class that handles linking of various elements in the backend.
  *
  * @constructor
  *   Create a new context.
  *
  * @param varLocations
  *   A mutable map that stores the locations of variables.
  * @param arrElemSizes
  *   A mutable map that stores the sizes of array elements.
  * @param arrLocIdent
  *   A mutable map that stores the identifiers of array locations.
  * @param arrElemSize
  *   The size of an element of an array, default is DWORD.
  * @param pairElemSizeFst
  *   The size of the first element of a pair, default is QWORD.
  * @param pairElemSizeSnd
  *   The size of the second element of a pair, default is QWORD.
  * @param widgets
  *   A set that stores widgets.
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

  /** Generates a new generic register with an optional forced size.
    *
    * @param forcedSize
    *   An optional parameter specifying the size of the register. If not
    *   provided, the default size will be used.
    * @return
    *   A new instance of `GenericReg` with the specified or default size.
    */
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

  /** Adds a widget to the set of widgets and returns the name of the widget.
    *
    * @param widget
    *   The widget to be added.
    * @return
    *   The name of the added widget.
    */
  def addWidget(widget: Widget): String = {
    widgets += widget
    return widget.name
  }

  /** Collects all widgets by traversing their dependencies.
    *
    * This method uses a helper function to perform a breadth-first search (BFS)
    * to collect all widgets and their dependencies, ensuring that each widget
    * is visited only once.
    *
    * @return
    *   A sequence of all widgets including their dependencies.
    */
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
    ) ++ ctx.generateStringPool() :+ Text()

  /** Generates the epilogue of the assembly code, by collating all widgets.
    * @param ctx
    *   The code generation context.
    * @return
    *   A sequence of instructions representing the epilogue.
    */
  def epilogue(using ctx: CodegenCtx): Seq[Instr[RealReg]] = {
    ctx
      .collectAllWidgets()
      .flatMap(widget => widget.generate() :+ Newline[RealReg]())
  }
}
