package wacc.backend

import wacc.backend.RealReg._
import wacc.backend.Size._
import wacc.backend.GenericReg.Generic
import wacc.backend.GenericReg.RSPOffset
import wacc.backend.Operand.Imm

import wacc.util.CFG._

type Liveness = Map[
  Int,
  (
      Set[GenericReg],
      Seq[(Set[GenericReg], Instr[GenericReg], Set[GenericReg])],
      Set[GenericReg]
  )
]

object RegisterAllocator {

  /** Computes the liveness information for each block in the control flow
    * graph.
    *
    * @param cfg
    *   The control flow graph.
    * @return
    *   A map where each key is a block ID and the value is a tuple containing:
    *   - The set of live-in registers for the block.
    *   - A sequence of tuples for each instruction in the block, where each
    *     tuple contains:
    *     - The set of live-in registers before the instruction.
    *     - The instruction itself.
    *     - The set of live-out registers after the instruction.
    *   - The set of live-out registers for the block.
    */
  def computeLiveness(cfg: CFG[GenericReg]): Liveness = {
    var liveOut = cfg.blocks.keys.map(id => id -> Set[GenericReg]()).toMap
    var changed = true

    while (changed) {
      changed = false

      for (id <- cfg.blocks.keys.toSeq.sorted.reverse) {
        val block = cfg.blocks(id)
        val newOut = block.successors
          .flatMap(succId =>
            computeBlockLiveIn(cfg.blocks(succId), liveOut(succId))
          )
          .toSet

        if (newOut != liveOut(id)) {
          liveOut = liveOut.updated(id, newOut)
          changed = true
        }
      }
    }

    cfg.blocks.map { case (id, block) =>
      val blockLiveOut = liveOut(id)
      val blockLivenessInfo =
        computeBlockLiveness(block.instructions, blockLiveOut)
      val blockLiveIn =
        if (blockLivenessInfo.nonEmpty) blockLivenessInfo.head._1
        else Set[GenericReg]()

      id -> (blockLiveIn, blockLivenessInfo, blockLiveOut)
    }
  }

  /** Computes the live-in registers for a basic block given its live-out
    * registers.
    *
    * @param block
    *   The basic block.
    * @param blockLiveOut
    *   The set of live-out registers for the block.
    * @return
    *   The set of live-in registers for the block.
    */
  private def computeBlockLiveIn(
      block: BasicBlock[Instr[GenericReg]],
      blockLiveOut: Set[GenericReg]
  ): Set[GenericReg] = {
    var liveOut = blockLiveOut
    var liveIn = Set[GenericReg]()

    for (instr <- block.instructions.reverse) {
      liveIn = (liveOut -- instr.dstRegs) ++ instr.srcRegs
      liveOut = liveIn
    }

    liveIn
  }

  /** Computes the liveness information for each instruction in a block.
    *
    * @param instrs
    *   The sequence of instructions in the block.
    * @param initialLiveOut
    *   The initial set of live-out registers for the block.
    * @return
    *   A sequence of tuples for each instruction, where each tuple contains:
    *   - The set of live-in registers before the instruction.
    *   - The instruction itself.
    *   - The set of live-out registers after the instruction.
    */
  private def computeBlockLiveness(
      instrs: Seq[Instr[GenericReg]],
      initialLiveOut: Set[GenericReg]
  ): Seq[(Set[GenericReg], Instr[GenericReg], Set[GenericReg])] = {
    var liveOut = initialLiveOut
    val result = instrs.reverse.map { instr =>
      val liveIn = (liveOut -- instr.dstRegs) ++ instr.srcRegs
      val liveTuple = (liveIn, instr, liveOut)
      liveOut = liveIn
      liveTuple
    }.reverse
    result
  }

  /** Applies the register colouring to the instructions.
    *
    * @param instrs
    *   The sequence of instructions.
    * @param colouring
    *   The map of generic registers to real registers.
    * @param sizeMap
    *   The map of generic registers to their sizes.
    * @return
    *   A sequence of instructions with real registers.
    * @throws Exception
    *   if a register is not found in the colouring map.
    */
  private def applyColouring(
      instrs: Seq[Instr[GenericReg]],
      colouring: Map[GenericReg, Dst[RealReg]],
      sizeMap: Map[Integer, Size],
      rspOffset: Int
  ): Seq[Instr[RealReg]] = {
    instrs.flatMap { instr =>
      instr.mapToRealReg {
        case RSPOffset() => Imm(rspOffset)
        case x: MappedGenericReg =>
          x.reg.forceSize(
            instr.forcedSize.getOrElse(x.reg.size)
          )
        case reg: Generic =>
          colouring
            .collectFirst {
              case (Generic(k, s), v) if k == reg.id => v.forceSize(s)
            }
            .getOrElse(
              throw new Exception(s"Register $reg not found in colouring")
            )
            .forceSize(
              instr.forcedSize.getOrElse(sizeMap.getOrElse(reg.id, QWORD))
            )
      }
    }
  }

  /** Allocates registers for the given sequence of instructions.
    *
    * @param cfg
    *   The control flow graph.
    * @param instrs
    *   The sequence of instructions with generic registers.
    * @return
    *   A sequence of instructions with real registers.
    */
  def allocate(
      cfg: CFG[GenericReg],
      instrs: Seq[Instr[GenericReg]]
  ): Seq[Instr[RealReg]] = {
    val liveness = computeLiveness(cfg)
    val graph = buildInterferenceGraph(liveness)
    val (colouring, rspOffset) = colourGraph(graph, available)
    val (instrs2, sizeMap) = createSizeMap(instrs)

    applyColouring(instrs2, colouring, sizeMap, rspOffset)
  }
}
