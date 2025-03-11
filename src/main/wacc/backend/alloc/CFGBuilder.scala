package wacc.backend

import scala.collection.mutable
import wacc.backend.Instr._
import wacc.util.CFG._

type CFG[T <: Reg[T]] = ControlFlowGraph[Instr[T]]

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

