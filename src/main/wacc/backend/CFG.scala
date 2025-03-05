package wacc.backend

import scala.collection.mutable
import wacc.backend.Instr.Jump
import wacc.backend.Instr.Label
import wacc.backend.Instr.Jmp
import wacc.backend.Instr.Call
import wacc.backend.Instr.BuiltinLabel

object CFG {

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
  case class BasicBlock(
      id: Int,
      instructions: Seq[Instr[GenericReg]],
      successors: Seq[Int] = Seq(),
      predecessors: Seq[Int] = Seq()
  ) {
    override def toString: String = {
      val instrStr = instructions.mkString("\n    ")
      val succStr = successors.mkString(", ")
      val predStr = predecessors.mkString(", ")
      s"BasicBlock($id):\n  Instructions:\n    $instrStr\n  Successors: $succStr\n  Predecessors: $predStr"
    }
  }

  /** Represents a control flow graph.
    *
    * @param blocks
    *   The map of block IDs to basic blocks.
    */
  case class ControlFlowGraph(blocks: Map[Int, BasicBlock]) {

    /** Returns the entry block of the control flow graph.
      *
      * @return
      *   The entry basic block.
      */
    def entry: BasicBlock = blocks(0)

    /** Returns the exit block of the control flow graph.
      *
      * @return
      *   The exit basic block.
      * @throws Exception
      *   if no exit block is found.
      */
    def exit: BasicBlock = blocks.values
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

    /** Prints the control flow graph to the console.
      */
    def printCFG(): Unit = {
      println(this.toString)
    }

    override def toString: String = {
      blocks.values.mkString("\n\n")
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
  def buildCFG(instrs: Seq[Instr[GenericReg]]): ControlFlowGraph = {
    var blockId = 0
    val blocks = mutable.Map[Int, BasicBlock]()
    var currentBlock = Seq[Instr[GenericReg]]()
    var leaders = Set(0)

    // Identify leaders in the instruction sequence
    for (i <- instrs.indices) {
      instrs(i) match {
        case jump: Jump[?] =>
          leaders += i + 1
          leaders += instrs.indexWhere {
            case label: Label[?] => label.n == jump.label.n
            case _               => false
          }
        case Call(label) =>
          leaders += i + 1
          leaders += instrs.indexWhere {
            case x: Label[?] => x.n == label.n
            case _           => false
          }
        case label: Label[?] =>
          leaders += i
        case _ => ()
      }
    }

    // Create basic blocks based on leaders
    for (i <- instrs.indices) {
      if (leaders.contains(i) && currentBlock.nonEmpty) {
        blocks(blockId) = BasicBlock(blockId, currentBlock)
        blockId += 1
        currentBlock = Seq()
      }
      currentBlock = currentBlock :+ instrs(i)
    }

    if (currentBlock.nonEmpty) {
      blocks(blockId) = BasicBlock(blockId, currentBlock)
    }

    // Set successors and predecessors for each block
    for ((id, block) <- blocks) {
      block.instructions.lastOption match {
        case Some(jump: Jump[?]) =>
          val targetBlockIdOpt = blocks
            .find(_._2.instructions.exists {
              case label: Label[?] => label.n == jump.label.n
              case _               => false
            })
            .map(_._1)

          val successors = jump match {
            case _: Jmp[?] => targetBlockIdOpt.toSeq
            case _: Jump[?] =>
              targetBlockIdOpt.toSeq :+ (id + 1)
          }

          blocks(id) = block.copy(successors = successors)

          for (succ <- successors) {
            blocks(succ) =
              blocks(succ).copy(predecessors = blocks(succ).predecessors :+ id)
          }
        case Some(Call(label))
            if !label.isInstanceOf[BuiltinLabel[GenericReg]] =>
          val targetBlockId = blocks
            .find(_._2.instructions.exists {
              case x: Label[?] => x.n == label.n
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
            blocks(id) = block.copy(successors = Seq(id + 1))
            blocks(id + 1) = blocks(id + 1)
              .copy(predecessors = blocks(id + 1).predecessors :+ id)
          }
      }
    }

    ControlFlowGraph(blocks.toMap)
  }
}
