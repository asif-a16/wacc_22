package wacc.backend

import scala.collection.mutable
import wacc.backend.Instr._

type CFG[T <: Reg[T]] = ControlFlowGraph[Instr[T]]

/** Represents a basic block in the control flow graph.
  *
  * @param id
  *   The unique identifier of the basic block.
  * @param instructions
  *   The sequence of instructions in the basic block.
  * @param successors
  *   The sequence of successor block IDs.
  * @param predecessors
  *   The sequence of predecessor block IDs.
  */
case class BasicBlock[T](
    id: Int,
    instructions: Seq[T],
    successors: Seq[Int] = Seq(),
    predecessors: Seq[Int] = Seq()
)

/** Represents a control flow graph.
  *
  * @param blocks
  *   The map of block IDs to basic blocks.
  */
case class ControlFlowGraph[T](blocks: Map[Int, BasicBlock[T]]) {

  /** Returns the entry block of the control flow graph.
    *
    * @return
    *   The entry basic block.
    */
  def entry: BasicBlock[T] = blocks(0)

  /** Returns the exit block of the control flow graph.
    *
    * @return
    *   The exit basic block.
    * @throws Exception
    *   if no exit block is found.
    */
  def exit: BasicBlock[T] = blocks.values
    .find(_.successors.isEmpty)
    .getOrElse(throw new Exception("No exit block found"))

  /** Finds back edges in the control flow graph.
    *
    * @return
    *   A set of tuples representing back edges.
    */
  def findBackEdges(): Set[(Int, Int)] = {
    val visited = mutable.Set[Int]()
    val finished = mutable.Set[Int]()
    val backEdges = mutable.Set[(Int, Int)]()

    /** Depth-first search to find back edges.
      *
      * @param node
      *   The current node being visited.
      */
    def dfs(node: Int): Unit = {
      visited += node
      for (succ <- blocks(node).successors) {
        if (visited.contains(succ) && !finished.contains(succ)) {
          backEdges += ((node, succ))
        } else if (!visited.contains(succ)) {
          dfs(succ)
        }
      }
      finished += node
    }

    dfs(entry.id)
    backEdges.toSet
  }

  /** Flattens the control flow graph (CFG) into a sequence of instructions.
    *
    * This method sorts the blocks by their keys, extracts the instructions from
    * each block, and concatenates them into a single sequence.
    *
    * @tparam T
    *   The type of the instructions.
    * @return
    *   A sequence of instructions in the order defined by the sorted blocks.
    */
  def flatten(): Seq[T] = {
    val sortedBlocks = blocks.toSeq.sortBy(_._1).map(_._2)
    sortedBlocks.flatMap(_.instructions)
  }

  /** Prints the control flow graph in a readable format.
    */
  def printCFG(): Unit = {
    val sortedBlocks = blocks.toSeq.sortBy(_._1)
    for ((id, block) <- sortedBlocks) {
      println(s"Block $id:")
      println("  Instructions:")
      block.instructions.foreach(instr => println(s"    $instr"))
      println(s"  Successors: ${block.successors.mkString(", ")}")
      println(s"  Predecessors: ${block.predecessors.mkString(", ")}")
      println()
    }
  }
}

/** Builds a control flow graph from a sequence of instructions.
  *
  * @param instrs
  *   The sequence of instructions.
  * @return
  *   The constructed control flow graph.
  * @throws Exception
  *   if a target label is not found.
  */
def buildCFG[T <: Reg[T]](instrs: Seq[Instr[T]]): CFG[T] = {
  var blockId = 0
  val blocks = mutable.Map[Int, BasicBlock[Instr[T]]]()
  var currentBlock = Seq[Instr[T]]()
  var leaders = Set(0)
  var seenFirstReturn = false

  // Identify leaders in the instruction sequence
  for (i <- instrs.indices) {
    instrs(i) match {
      case jump: Jump[T] =>
        leaders += i + 1
        leaders += instrs.indexWhere {
          case label: Label[T] => label.n == jump.label.n
          case _               => false
        }
      case Call(label, _) =>
        leaders += i + 1
        leaders += instrs.indexWhere {
          case x: Label[T] => x.n == label.n
          case _           => false
        }
      case label: Label[T] =>
        leaders += i
      case _ => ()
    }
  }

  // Create basic blocks based on leaders
  for (i <- instrs.indices) {
    if (leaders.contains(i) && currentBlock.nonEmpty) {
      blocks(blockId) = BasicBlock[Instr[T]](blockId, currentBlock)
      blockId += 1
      currentBlock = Seq()
    }
    currentBlock = currentBlock :+ instrs(i)
  }

  if (currentBlock.nonEmpty) {
    blocks(blockId) = BasicBlock[Instr[T]](blockId, currentBlock)
  }

  // Set successors and predecessors for each block
  for ((id, block) <- blocks) {
    block.instructions.lastOption match {
      case Some(jump: Jump[T]) =>
        val targetBlockIdOpt = blocks
          .find(_._2.instructions.exists {
            case label: Label[T] => label.n == jump.label.n
            case _               => false
          })
          .map(_._1)

        val successors = jump match {
          case _: Jmp[T] => targetBlockIdOpt.toSeq
          case _: Jump[T] =>
            targetBlockIdOpt.toSeq :+ (id + 1)
        }

        blocks(id) = block.copy(successors = successors)

        for (succ <- successors) {
          blocks(succ) =
            blocks(succ).copy(predecessors = blocks(succ).predecessors :+ id)
        }
      case Some(Call(label, _)) if !label.isInstanceOf[BuiltinLabel[T]] =>
        val targetBlockId = blocks
          .find(_._2.instructions.exists {
            case x: Label[T] => x.n == label.n
            case _           => false
          })
          .map(_._1)
          .getOrElse(
            throw new Exception(s"Target label $label not found")
          )

        val successors = Seq(targetBlockId, id + 1)

        blocks(id) = block.copy(successors = successors)

        for (succ <- successors) {
          blocks(succ) =
            blocks(succ).copy(predecessors = blocks(succ).predecessors :+ id)
        }

      case _ =>
        if (id + 1 < blocks.size) {
          val isRetBlock = block.instructions.takeRight(2).exists {
            case _: Ret[T] => true
            case _         => false
          }

          if (!seenFirstReturn && isRetBlock) {
            // End of main function should have no successor
            seenFirstReturn = true
            blocks(id) = block.copy(successors = Seq())
          } else {
            blocks(id) = block.copy(successors = Seq(id + 1))
            blocks(id + 1) = blocks(id + 1)
              .copy(predecessors = blocks(id + 1).predecessors :+ id)
          }
        }
    }
  }

  ControlFlowGraph[Instr[T]](blocks.toMap)
}
