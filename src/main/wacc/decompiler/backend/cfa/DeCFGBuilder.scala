package wacc.decompiler.backend.cfa

import wacc.decompiler.frontend._
import wacc.util.CFG._

import scala.collection.mutable

/** Type alias for a Control Flow Graph (CFG) with DeInstr as the instruction
  * type.
  */
type CFG = ControlFlowGraph[DeInstr]

/** Builds a Control Flow Graph (CFG) from a sequence of DeInstr instructions.
  *
  * @param instrs
  *   A sequence of DeInstr instructions to be converted into a CFG.
  * @param ignoreUnlinked
  *   A flag to ignore unlinked labels.
  * @return
  *   A ControlFlowGraph[DeInstr] representing the control flow of the given
  *   instructions.
  */
def buildCFG(instrs: Seq[DeInstr], ignoreUnlinked: Boolean = false): CFG = {
  var blockId = 0
  val blocks = mutable.Map[Int, BasicBlock[DeInstr]]()
  var currentBlock = Seq[DeInstr]()
  var leaders = Set(0)

  for (i <- instrs.indices) {
    instrs(i) match {
      case jump: DeJump =>
        leaders += i + 1
        leaders += instrs.indexWhere {
          case DeLabel(label) => label == jump.label
          case _              => false
        }
      case DeCall(l1) =>
        leaders += i + 1
        leaders += instrs.indexWhere {
          case DeLabel(l2) => l2 == l1
          case _           => false
        }
      case DeLabel(_) =>
        leaders += i
      case _ => ()
    }
  }

  // Create basic blocks based on leaders
  for (i <- instrs.indices) {
    if (leaders.contains(i) && currentBlock.nonEmpty) {
      blocks(blockId) = BasicBlock[DeInstr](blockId, currentBlock)
      blockId += 1
      currentBlock = Seq()
    }
    currentBlock = currentBlock :+ instrs(i)
  }

  if (currentBlock.nonEmpty) {
    blocks(blockId) = BasicBlock[DeInstr](blockId, currentBlock)
  }

  // Set successors and predecessors for each block
  for ((id, block) <- blocks) {
    block.instructions.lastOption match {
      case Some(j: DeJump) =>
        val targetBlockIdOpt = blocks
          .find(_._2.instructions.exists {
            case DeLabel(l) => l == j.label
            case _          => false
          })
          .map(_._1)

        val successors = j match {
          case _: DeJmp => targetBlockIdOpt.toSeq
          case _: DeJump =>
            targetBlockIdOpt.toSeq :+ (id + 1)
        }

        blocks(id) = block.copy(successors = successors)

        for (succ <- successors) {
          blocks(succ) =
            blocks(succ).copy(predecessors = blocks(succ).predecessors :+ id)
        }
      case Some(DeCall(label)) =>
        val targetBlockId = blocks
          .find(_._2.instructions.exists {
            case DeLabel(x) => x == label
            case _          => false
          })
          .map(_._1)
          .getOrElse(
            if (ignoreUnlinked)
              -1
            else
              throw new Exception(s"Target label $label not found")
          )

        val successors = (if (id + 1 < blocks.size) Seq(id + 1) else Seq())
          ++ (if (targetBlockId == -1) Seq() else Seq(targetBlockId))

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

  // Merge consecutive jumps to the same label into the same block from two differnet blocks
  blocks.toSeq.sliding(2).foreach {
    case Seq((id1, block1), (id2, block2)) =>
      if (block1.instructions.lastOption.exists(_.isInstanceOf[DeJump]) &&
          block2.instructions.headOption.exists(_.isInstanceOf[DeJump])) {
        val jump = block1.instructions.last.asInstanceOf[DeJump]
        val jump2 = block2.instructions.head.asInstanceOf[DeJump]

        if (jump.label == jump2.label) {
          blocks(id1) = block1.copy(
            instructions = block1.instructions ++ block2.instructions
          )
          blocks(id2) = block2.copy(instructions = Seq())
        }
      }
  }

  ControlFlowGraph[DeInstr](blocks.toMap)
}
