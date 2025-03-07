package wacc.backend.optimisation

import wacc.backend._
import wacc.backend.Instr._

import scala.collection.mutable

type CFG = ControlFlowGraph[GenericReg]
type Block = BasicBlock[GenericReg]
type Instrs = Seq[Instr[GenericReg]]

class CFAOptimisation(val cfg: CFG) extends PreOpt {
  override def optimise(instrs: Instrs): Instrs = {

    var cfg = buildCFG(instrs)

    cfg = noRedundancy(cfg)

    cfg.printCFG()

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
  private def noRedundancy(cfg: CFG): CFG = {
    val newBlocks = cfg.blocks.map { case (id, block) =>
      val optimizedBlock = block.instructions.lastOption match {
        case Some(jump: Jump[GenericReg]) if jump.isInstanceOf[Jmp[GenericReg]] =>
          val target = jump.label.n
          val targetBlockId = cfg.blocks
            .find(_._2.instructions.exists {
              case label: Label[GenericReg] => label.n == target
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

  private def computeEffects(cfg: CFG): Map[Int, Boolean] = {
    val cache = mutable.Map[Int, Boolean]()

    def hasEffects(blockId: Int): Boolean = {
      if (cache.contains(blockId)) return cache(blockId)

      val block = cfg.blocks(blockId)
      val effect =
        instrsHaveEffects(block.instructions) || block.successors.exists(
          hasEffects
        )
      cache(blockId) = effect
      effect
    }

    cfg.blocks.keys.map(id => id -> hasEffects(id)).toMap
  }

  private def instrsHaveEffects(instrs: Instrs): Boolean = instrs.exists {
    // case _: Mov[RealReg] | _: Ldr[RealReg] | _: Str[RealReg] => true
    case _                                                   => false
  }
}
