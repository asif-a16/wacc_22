package wacc.decompiler.backend.cfa

import wacc.decompiler.frontend._

import scala.collection.mutable

/** Represents a block in the Control Flow Analysis (CFA).
  */
sealed trait CFABlock {

  /** Prints the CFA block with the specified indentation.
    * @param indent
    *   The number of spaces to indent.
    */
  def printCFA(indent: Int = 0): Unit = {
    val i = " ".repeat(indent)
    this match {
      case CFAInstrs(instrs) =>
        println(i + ">>> Instructions:")
        instrs.foreach(x => println(i + x))
      case CFAIfElse(condition, ifBlock, elseBlock) =>
        println(i + ">>> If-Else:")
        println(i + "  Condition:")
        condition.instrs.foreach(x => println(i + "  " + x))
        println(i + "  If Block:")
        ifBlock.printCFA(indent + 4)
        println(i + "  Else Block:")
        elseBlock.printCFA(indent + 4)
      case CFALoop(precond, condition, body) =>
        println(i + ">>> Loop:")
        println(i + "  Precondition:")
        precond.foreach(_.printCFA(indent + 4))
        println(i + "  Condition:")
        condition.instrs.foreach(x => println(i + "  " + x))
        println(i + "  Body:")
        body.foreach(_.printCFA(indent + 4))
    }
  }
}

/** Represents a sequence of instructions in the CFA.
  * @param instrs
  *   The sequence of instructions.
  */
case class CFAInstrs(
    val instrs: Seq[DeInstr]
) extends CFABlock

/** Represents an if-else block in the CFA.
  * @param condition
  *   The condition of the if-else block.
  * @param ifBlock
  *   The block of instructions to execute if the condition is true.
  * @param elseBlock
  *   The block of instructions to execute if the condition is false.
  */
case class CFAIfElse(
    val condition: CFAInstrs,
    val ifBlock: CFABlock,
    val elseBlock: CFABlock
) extends CFABlock

/** Represents a loop in the CFA.
  * @param precondition
  *   The precondition blocks of the loop.
  * @param condition
  *   The condition of the loop.
  * @param body
  *   The body blocks of the loop.
  */
case class CFALoop(
    val precondition: Seq[CFABlock],
    val condition: CFAInstrs,
    val body: Seq[CFABlock]
) extends CFABlock

/** Represents a function in the CFA.
  * @param name
  *   The name of the function.
  * @param blocks
  *   The blocks of the function.
  */
case class CFAFunction(
    val name: String,
    val isMain: Boolean,
    val blocks: Seq[CFABlock]
) {

  /** Prints the CFA of the function.
    */
  def printCFA(): Unit = {
    println(s"Function: $name")
    blocks.foreach(_.printCFA())
    println("-------------------------------------------------")
    println("-------------------------------------------------")
    println("-------------------------------------------------")
    println("-------------------------------------------------")
  }
}

/** Consumes the CFA conversion for the given CFG.
  * @param cfg
  *   The control flow graph.
  * @param avail
  *   The available blocks.
  * @param loops
  *   The set of loops.
  * @param ifElseBlocks
  *   The set of if-else blocks.
  * @return
  *   A tuple containing the CFA block and the remaining available blocks.
  */
def consumeCFAConversion(
    cfg: CFG,
    avail: Seq[Int],
    loops: Set[(Seq[Int], Int, Seq[Int])],
    ifElseBlocks: Set[(Int, Int, Int)]
): (CFABlock, Seq[Int]) = {
  val curr = avail.head

  // Check if the current block is a loop
  if (loops.exists(_._1.head == curr)) {
    val (loop, start, end) = loops.find(_._1.contains(curr)).get
    val newLoops = loops.filterNot(_ == (loop, start, end))
    val precond =
      convertGroupToCFA(cfg, loop.takeWhile(_ != start), newLoops, ifElseBlocks)
    val condition = CFAInstrs(cfg.blocks(start).instructions)
    val body = convertGroupToCFA(cfg, end, newLoops, ifElseBlocks)
    return (
      CFALoop(precond, condition, body),
      avail.dropWhile(_ != end.last) match {
        case Nil => Nil
        case x   => x.tail
      }
    )
  }

  // Check if the current block is an if-else block
  if (ifElseBlocks.exists(_._1 == curr)) {
    val (a, b, c) = ifElseBlocks.find(_._1 == curr).get
    val newIfElseBlocks = ifElseBlocks.filterNot(_ == (a, b, c))
    val condition = CFAInstrs(cfg.blocks(a).instructions)
    val ifBlock = convertGroupToCFA(cfg, Seq(b), loops, newIfElseBlocks)
    val elseBlock = convertGroupToCFA(cfg, Seq(c), loops, newIfElseBlocks)
    return (
      CFAIfElse(condition, ifBlock.head, elseBlock.head),
      avail.dropWhile(_ != Math.max(b, c)).tail
    )
  }

  val block = CFAInstrs(cfg.blocks(curr).instructions)
  (block, avail.tail)
}

/** Converts a group of blocks to CFA.
  * @param cfg
  *   The control flow graph.
  * @param a
  *   The sequence of blocks to convert.
  * @param loops
  *   The set of loops.
  * @param ifElseBlocks
  *   The set of if-else blocks.
  * @return
  *   The sequence of CFA blocks.
  */
def convertGroupToCFA(
    cfg: CFG,
    a: Seq[Int],
    loops: Set[(Seq[Int], Int, Seq[Int])],
    ifElseBlocks: Set[(Int, Int, Int)]
): Seq[CFABlock] = {
  var avail = a
  val blocks = mutable.ListBuffer[CFABlock]()

  while (avail.nonEmpty) {
    val (block, newAvail) =
      consumeCFAConversion(cfg, avail, loops, ifElseBlocks)
    blocks += block
    avail = newAvail
  }

  blocks.toSeq
}

/** Converts the CFG to CFA.
  * @param cfg
  *   The control flow graph.
  * @param loops
  *   The set of loops.
  * @param ifElseBlocks
  *   The set of if-else blocks.
  * @return
  *   The sequence of CFA blocks.
  */
def convertToCFA(
    cfg: CFG,
    loops: Set[(Seq[Int], Int, Seq[Int])],
    ifElseBlocks: Set[(Int, Int, Int)]
) = {
  convertGroupToCFA(cfg, cfg.blocks.keys.toSeq, loops, ifElseBlocks)
}

/** Extracts the function data from the given instructions.
  * @param instrs
  *   The sequence of instructions.
  * @return
  *   The CFA function.
  */
def extractFuncData(instrs: Seq[DeInstr]): CFAFunction = {
  val name = instrs.head.asInstanceOf[DeLabel].name

  val cfg = buildCFG(instrs, ignoreUnlinked = true)

  val dominators = cfg.computeDominators()

  val loops: Set[List[Int]] = cfg
    .findLoops(dominators, _.isInstanceOf[DeCall])
    .map(cfg.orderLoopBlocks(_))

  val controlDependencies: Set[(Int, Int, Int)] = cfg.detectIfThenElse()

  var ifElseBlocks = Set[(Int, Int, Int)]()
  var loopBodies = Set[(Seq[Int], Int, Seq[Int])]()
  for (loop <- loops) {
    val next = loop.last + 1
    for ((a, b, c) <- controlDependencies) {
      var isLoopDep = false
      if (loop.contains(a)) {
        if (loop.contains(b) && c == next) {
          loopBodies += ((loop, a, loop.dropWhile(_ != b)))
          isLoopDep = true
        }
        if (loop.contains(c) && b == next) {
          loopBodies += ((loop, a, loop.dropWhile(_ != c)))
          isLoopDep = true
        }
      }
      if (!isLoopDep) {
        ifElseBlocks += ((a, b, c))
      }
    }
  }

  println(loopBodies)
  println(ifElseBlocks)

  val cfaBlocks = convertToCFA(cfg, loopBodies, ifElseBlocks)

  // TODO: Generic main functions with globl directive
  CFAFunction(name, name == "main", cfaBlocks)
}

// /** Converts the given instructions to CFA functions.
//   * @param instrs
//   *   The sequence of instructions.
//   * @return
//   *   The sequence of CFA functions.
//   */
// def cfa(instrs: Seq[DeInstr]): Seq[CFAFunction] = {
//   val funcs = splitFuncs(instrs)
//   funcs.map(extractFuncData)
// }
