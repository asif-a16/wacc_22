package wacc.backend.optimisation

import wacc.backend._
import wacc.backend.Instr._
import wacc.backend.Operand._
import wacc.util.CFG._

import scala.collection.mutable

type Graph = CFG[GenericReg]
type Block = BasicBlock[Instr[GenericReg]]
type Instrs = Seq[Instr[GenericReg]]

/** Class for performing control flow analysis (CFA) optimizations on a control
  * flow graph (CFG).
  *
  * @param cfg
  *   The control flow graph to be optimized.
  */
class CFAOptimisation(val cfg: Graph) extends PreOpt {

  /** Optimizes the given sequence of instructions by building a CFG, removing
    * redundancy, and eliminating dead code.
    *
    * @param instrs
    *   The sequence of instructions to be optimized.
    * @return
    *   The optimized sequence of instructions.
    */
  override def optimise(instrs: Instrs): Instrs = {
    var cfg = buildCFG(instrs)

    cfg = noRedundancy(cfg)
    cfg = noDeadCode(cfg)

    val flat = cfg.flatten()

    // Remove any pop instruction that does not have a corresponding push
    val pushCount = mutable.Map[GenericReg, Int]().withDefaultValue(0)
    val popCount = mutable.Map[GenericReg, Int]().withDefaultValue(0)

    flat.foreach {
      case Push(reg: GenericReg) => pushCount(reg) += 1
      case Pop(reg: GenericReg)  => popCount(reg) += 1
      case _          => // do nothing
    }

    flat.filter {
      case Pop(reg: GenericReg) => popCount(reg) <= pushCount(reg)
      case _         => true
    }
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
  private def noRedundancy(cfg: Graph): Graph = {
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

  /** Eliminates dead code from the given control flow graph (CFG).
    *
    * @param cfg
    *   The input control flow graph that needs to be optimized.
    * @return
    *   A new ControlFlowGraph with dead code removed.
    */
  def noDeadCode(cfg: Graph): Graph = {

    val lastBlockId = cfg.blocks.keys.max

    val effects = computeEffects(cfg)

    def hasDependentMatching(
        block: Block,
        visited: Set[Int] = Set()
    ): Boolean = {
      if visited.contains(block.id) then false
      else {
        val lastNodes =
          cfg.blocks.values.filter(_.successors.isEmpty).map(_.id).toSet

        def checkSuccessor(blockId: Int, visited: Set[Int]): Boolean = {
          if lastNodes.contains(blockId) || visited.contains(blockId) then false
          else {
            cfg.blocks
              .get(blockId)
              .exists(nextBlock =>
                effects(nextBlock.id) || nextBlock.successors.exists(succId =>
                  checkSuccessor(succId, visited + blockId)
                )
              )
          }
        }

        effects(block.id) || block.successors.exists(succId =>
          checkSuccessor(succId, visited + block.id)
        )
      }
    }

    val deadBlocks = cfg.blocks.map { case (i, b) =>
      i -> (i == lastBlockId || hasDependentMatching(b))
    }

    ControlFlowGraph(cfg.blocks.map { case (id, block) =>
      if (!deadBlocks(id)) {
        id -> block.copy(instructions = block.instructions.collect {
          case i: CFAPreservative => i
        })
      } else
        id -> block
    })
  }

  /** Computes the effects of each block in the control flow graph (CFG).
    *
    * @param cfg
    *   The input control flow graph.
    * @return
    *   A map from block IDs to a boolean indicating whether the block has
    *   effects.
    */
  def computeEffects(cfg: Graph): Map[Int, Boolean] = {
    val cache = mutable.Map[Int, Boolean]()
    val visited = mutable.Set[Int]()

    def hasEffects(
        blockId: Int,
        usedRegs: Set[GenericReg]
    ): Boolean = {
      if (cache.contains(blockId)) return cache(blockId)
      if (visited.contains(blockId)) return false

      visited += blockId
      val block = cfg.blocks(blockId)

      val effect = instrsHaveEffects(
        block.instructions,
        usedRegs
      )
      block.successors.foreach(
        hasEffects(_, usedRegs ++ block.instructions.flatMap(_.dstRegs).toSet)
      )
      cache(blockId) = effect
      effect
    }

    cfg.blocks.keys.map(id => id -> hasEffects(id, Set.empty)).toMap
  }

  /** Determines if the given sequence of instructions has any effects based on
    * the used registers.
    *
    * @param instrs
    *   The sequence of instructions to be checked.
    * @param usedRegs
    *   The set of registers that are used.
    * @return
    *   True if the instructions have effects, false otherwise.
    */
  private def instrsHaveEffects(
      instrs: Instrs,
      usedRegs: Set[GenericReg]
  ): Boolean = {

    def isUsed(operand: Operand[GenericReg]): Boolean = operand match {
      case r: GenericReg               => usedRegs.contains(r)
      case MemoryBase(b, _)            => isUsed(b)
      case MemoryBaseIndex(b, i, _, _) => isUsed(b) || isUsed(i)
      case MType(i)                    => isUsed(i)
      case _                           => false
    }

    instrs.exists {
      case Call(_, s)           => s
      case j: Jump[GenericReg]  => j.sideEffect
      case o: Instr[GenericReg] => o.dsts.exists(isUsed)
    }
  }
}
