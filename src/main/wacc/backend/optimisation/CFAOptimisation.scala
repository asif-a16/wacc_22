package wacc.backend.optimisation

import wacc.backend._
import wacc.backend.Instr._

import scala.collection.mutable

type CFG = ControlFlowGraph[RealReg]

class CFAOptimisation extends Optimisation {
  override def optimise(instrs: Seq[Instr[RealReg]]): Seq[Instr[RealReg]] = {

    var cfg = buildCFG(instrs)

    cfg = noRedundancy(cfg)
    cfg = noDeadCode(cfg)

    cfg.flatten()
  }

  /** This method performs an optimization on the given control flow graph (CFG)
    * to remove any redundant instructions or nodes. The goal is to simplify the
    * CFG by eliminating unnecessary elements, which can improve the performance
    * and readability of the generated code.
    *
    * @param cfg
    *   The input control flow graph that needs to be optimized. It is
    *   represented as a ControlFlowGraph of RealReg.
    * @return
    *   A new ControlFlowGraph of RealReg that has no redundant instructions or
    *   nodes.
    */
  def noRedundancy(cfg: CFG): CFG = {
    val newBlocks = cfg.blocks.map { case (id, block) =>
      val optimizedBlock = block.instructions.lastOption match {
        case Some(jump: Jump[RealReg]) if jump.isInstanceOf[Jmp[RealReg]] =>
          val target = jump.label.n
          val targetBlockId = cfg.blocks
            .find(_._2.instructions.exists {
              case label: Label[RealReg] => label.n == target
              case _                     => false
            })
            .map(_._1)

          if (targetBlockId.contains(id + 1)) {
            (id, block.copy(instructions = block.instructions.dropRight(1)))
          } else {
            (id, block)
          }

        case _ => (id, block)
      }

      optimizedBlock
    }

    ControlFlowGraph(newBlocks.toMap)
  }

  /** Removes dead code from the control flow graph (CFG) by eliminating
    * unreachable blocks.
    *
    * This method performs a breadth-first search (BFS) starting from the entry
    * block of the CFG to identify all reachable blocks. It then filters out the
    * unreachable blocks and updates the successors and predecessors of the
    * remaining blocks accordingly.
    *
    * @param cfg
    *   The control flow graph to be optimized.
    * @return
    *   A new control flow graph with dead code removed.
    */
  def noDeadCode(cfg: CFG): CFG = {
    val reachableBlocks = mutable.Set[Int]()
    val queue = mutable.Queue[Int]()

    queue.enqueue(cfg.entry.id)
    reachableBlocks += cfg.entry.id

    while (queue.nonEmpty) {
      val blockId = queue.dequeue()
      val successors = cfg.blocks(blockId).successors

      for (succ <- successors) {
        if (!reachableBlocks.contains(succ)) {
          reachableBlocks += succ
          queue.enqueue(succ)
        }
      }
    }

    val newBlocks = cfg.blocks.filter { case (id, _) =>
      reachableBlocks.contains(id)
    }

    val updatedBlocks = newBlocks.map { case (id, block) =>
      val updatedSuccessors = block.successors.filter(reachableBlocks.contains)
      val updatedPredecessors =
        block.predecessors.filter(reachableBlocks.contains)

      (
        id,
        block.copy(
          successors = updatedSuccessors,
          predecessors = updatedPredecessors
        )
      )
    }

    ControlFlowGraph(updatedBlocks.toMap)
  }
}
