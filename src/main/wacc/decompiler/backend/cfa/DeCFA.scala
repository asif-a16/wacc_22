package wacc.decompiler.backend.cfa

import wacc.decompiler.frontend._

import scala.collection.mutable

/** Represents a block in the Control Flow Analysis (CFA).
  */
sealed trait CFABlock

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
  *   The blocks of instructions to execute if the condition is true.
  * @param elseBlock
  *   The blocks of instructions to execute if the condition is false.
  */
case class CFAIfElse(
    val condition: CFAInstrs,
    val ifBlock: Seq[CFABlock],
    val elseBlock: Seq[CFABlock]
) extends CFABlock

/** Represents a loop in the CFA.
  * @param condition
  *   The condition of the loop.
  * @param body
  *   The body blocks of the loop.
  */
case class CFALoop(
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
)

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
    loops: Set[(Int, Seq[Int])],
    ifElseBlocks: Set[(Int, Seq[Int], Seq[Int])]
): (CFABlock, Seq[Int]) = {
  val curr = avail.head

  // Check if the current block is a loop
  if (loops.exists(_._1 == curr)) {
    val (start, end) = loops.find(_._1 == curr).get
    val newLoops = loops.filterNot(_ == (start, end))
    val condition = CFAInstrs(cfg.blocks(start).instructions)
    val body = convertGroupToCFA(cfg, end, newLoops, ifElseBlocks)
    return (
      CFALoop(condition, body),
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
    val ifBlock = convertGroupToCFA(cfg, b, loops, newIfElseBlocks)
    val elseBlock = convertGroupToCFA(cfg, c, loops, newIfElseBlocks)
    return (
      CFAIfElse(condition, ifBlock, elseBlock),
      avail.dropWhile(_ != Math.max(b.last, c.last)).tail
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
    loops: Set[(Int, Seq[Int])],
    ifElseBlocks: Set[(Int, Seq[Int], Seq[Int])]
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
    loops: Set[(Int, Seq[Int])],
    ifElseBlocks: Set[(Int, Seq[Int], Seq[Int])]
) = {
  convertGroupToCFA(cfg, cfg.blocks.keys.toSeq.sorted, loops, ifElseBlocks)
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

  val loops: Set[(Int, Seq[Int])] = cfg
    .findLoops(dominators, _.isInstanceOf[DeCall])

  val controlDependencies: Set[(Int, Seq[Int], Seq[Int])] =
    cfg.detectIfThenElse()

  val cfaBlocks = convertToCFA(cfg, loops, controlDependencies)

  // TODO: Generic main functions with globl directive
  CFAFunction(name, name == "main", cfaBlocks)
}

/** Converts the given instructions to CFA functions.
  * @param funcs
  *   The sequence of sequence of instructions.
  * @return
  *   A tuple containing the main function and the other functions.
  */
def cfa(funcs: Seq[Seq[DeInstr]]): (CFAFunction, Seq[CFAFunction]) = {
  // TODO: use globl directive to determine main function
  val mainFunc = funcs.find(_.head.asInstanceOf[DeLabel].name == "main").get
  val otherFuncs = funcs.filterNot(_ == mainFunc)
  (extractFuncData(mainFunc), otherFuncs.map(extractFuncData))
}
