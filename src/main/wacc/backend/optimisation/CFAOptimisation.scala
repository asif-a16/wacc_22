package wacc.backend.optimisation

import wacc.backend._
import wacc.backend.Instr._
import wacc.backend.Operand._

import scala.collection.mutable

type CFG = ControlFlowGraph[GenericReg]
type Block = BasicBlock[GenericReg]
type Instrs = Seq[Instr[GenericReg]]

class CFAOptimisation(val cfg: CFG) extends PreOpt {
  override def optimise(instrs: Instrs): Instrs = {

    var cfg = buildCFG(instrs)

    cfg = noRedundancy(cfg)

    // cfg.printCFG()

    // Print all blocks with no effect:
    // val effects = computeEffects(cfg)
    // effects.foreach { case (id, effect) =>
    //   if (!effect) {
    //     println(s"Block $id has no effect")
    //     println(prettyPrint(cfg.blocks(id).instructions))
    //   }
    // }

    // cfg = noDeadCode(cfg)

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
        case Some(jump: Jump[GenericReg])
            if jump.isInstanceOf[Jmp[GenericReg]] =>
          val target = jump.label.n
          val targetBlockId = cfg.blocks
            .find(_._2.instructions.exists {
              case label: Label[GenericReg] => label.n == target
              case _                        => false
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

  def noDeadCode(cfg: CFG): CFG = {
    val effectsMap = computeEffects(cfg)
    val filteredBlocks = cfg.blocks.filter { case (id, _) => effectsMap(id) }

    var updatedBlocks = filteredBlocks.map { case (id, block) =>
      val newSuccessors = block.successors.filter(filteredBlocks.contains)
      val newPredecessors = block.predecessors.filter(filteredBlocks.contains)
      id -> block.copy(
        successors = newSuccessors,
        predecessors = newPredecessors
      )
    }

    if (updatedBlocks.isEmpty) {
      updatedBlocks += (0 -> BasicBlock(
        0,
        Seq(
          MainLabel(),
          Ret()
        )
      ))
    }

    ControlFlowGraph(updatedBlocks)
  }

  def computeEffects(cfg: CFG): Map[Int, Boolean] = {
    val cache = mutable.Map[Int, Boolean]()
    val visited = mutable.Set[Int]()
    val lastBlockId = cfg.blocks.keys.max

    def hasEffects(
        blockId: Int,
        usedRegs: Set[GenericReg]
    ): Boolean = {
      if (blockId == lastBlockId) return true
      if (cache.contains(blockId)) return cache(blockId)
      if (visited.contains(blockId)) return false

      visited += blockId
      val block = cfg.blocks(blockId)

      // Check if the current block has effects or if any of its successors have effects
      val effect = instrsHaveEffects(
        block.instructions,
        usedRegs
      ) || block.successors.exists(
        hasEffects(_, usedRegs ++ block.instructions.flatMap(_.dstRegs).toSet)
      )
      cache(blockId) = effect
      effect
    }

    cfg.blocks.keys.map(id => id -> hasEffects(id, Set.empty)).toMap
  }

  private def instrsHaveEffects(
      instrs: Instrs,
      usedRegs: Set[GenericReg]
  ): Boolean = {

    println(usedRegs)
    println(prettyPrint(instrs))

    def isUsed(operand: Operand[GenericReg]): Boolean = operand match {
      case r: GenericReg               => usedRegs.contains(r)
      case MemoryBase(b, _)            => isUsed(b)
      case MemoryBaseIndex(b, i, _, _) => isUsed(b) || isUsed(i)
      case MType(i)                    => isUsed(i)
      case _                           => false
    }

    instrs.exists {
      case Call(_, s)           => true
      case Ret()                => true
      case Pop(src)             => isUsed(src)
      case j: Jump[GenericReg]  => j.sideEffect
      case o: Instr[GenericReg] => o.dsts.exists(isUsed)
    }
  }
}
