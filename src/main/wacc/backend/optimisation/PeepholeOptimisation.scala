package wacc.backend.optimisation

import wacc.backend._
import wacc.backend.Instr._
import wacc.backend.Size._
import wacc.backend.RealReg.getType
import wacc.backend.Operand._
import wacc.util.min

import scala.collection.mutable

/** The `PeepholeOptimisation` class extends the `Optimisation` class and
  * implements peephole optimization techniques for the backend of the WACC
  * compiler. Peephole optimization is a method of improving the performance of
  * generated code by making small local changes to a short sequence of
  * instructions.
  */
class PeepholeOptimisation extends PostOpt {

  /** Performs peephole optimizations on a sequence of `Instr` objects.
    *
    * @param instrs
    *   A sequence of `Instr` objects to be optimized.
    * @return
    *   A sequence of optimized `Instr` objects.
    */
  override def optimise(instrs: Seq[Instr[RealReg]]): Seq[Instr[RealReg]] = {
    val regsReplaced = mutable.Map.empty[String, RealReg]
    val operatedRegs = findAllOperatedRegs(instrs)
    val usedLabels = findAllUsedLabels(instrs)

    @scala.annotation.tailrec
    def processInstructions(
        remaining: List[Instr[RealReg]],
        optimized: mutable.Builder[Instr[RealReg], List[Instr[RealReg]]]
    ): List[Instr[?]] = {
      remaining match {

        case ((label: JumpLabel[RealReg]) :: rest)
            if !usedLabels.contains(label) =>
          // Remove unused labels
          processInstructions(rest, optimized)

        case ((label: Jmp[RealReg]) :: (label2: Jmp[RealReg]) :: rest) =>
          // Remove unused jumps
          processInstructions(rest, optimized += label)

        case (Mov(reg1, reg0, _) ::
            Mov(reg3, reg2, _) :: Cmp(r11, r33) :: rest)
            if (allRealRegs(reg0, reg2, r11, r33, reg1, reg3)
              && reg1 == r11 && reg3 == r33) =>
                
          // Optimize redundant mov and cmp instructions
          val minSize = min(reg2.getSize, reg0.getSize)
          val sizedReg0 = reg0.asInstanceOf[RealReg].forceSize(minSize)
          val sizedReg2 = reg2.asInstanceOf[RealReg].forceSize(minSize)

          val newCmp = Cmp[RealReg](
            sizedReg0.asInstanceOf[Operand[RealReg]],
            sizedReg2.asInstanceOf[Operand[RealReg]]
          )
          processInstructions(rest, optimized += newCmp)

        // Optimise Multiplications
        case (Mov(reg1, reg0, _) ::
            Mov(reg3, reg2, _) :: IMul(r11, r33, _) :: rest)
            if (allRealRegs(reg0, reg2, r11, r33, reg1, reg3)
              && reg1 == r33 && reg3 == r11) =>
          // Optimize redundant mov and IMul instructions
          if (reg0 == r11) {
            val newMul = IMul[RealReg](
              reg0.asInstanceOf[Dst[RealReg]],
              reg2.asInstanceOf[Operand[RealReg]]
            )
            optimized += newMul
          } else {
            val newMul = IMul[RealReg](
              reg2.asInstanceOf[Dst[RealReg]],
              reg0.asInstanceOf[Operand[RealReg]]
            )
            val newMov = Mov(
              r11.asInstanceOf[RealReg],
              reg2.asInstanceOf[RealReg],
              Some(QWORD)
            )
            optimized += newMul
            optimized += newMov
          }
          processInstructions(rest, optimized)

        case (Mov(src1, Imm(value, size), s) ::
            Mov(dst, src2, _) :: rest)
            if (allRealRegs(src1, src2, dst) &&
              src1 == src2 &&
              !operatedRegs.contains(src1.asInstanceOf[RealReg])) =>
          // Replace immediate value mov with a single mov instruction
          val newMov =
            Mov(dst.forceSize(src1.getSize), Imm(value, size), s)

          regsReplaced += (
            getType(src1.asInstanceOf[RealReg]) ->
              dst.asInstanceOf[RealReg]
          )

          processInstructions(rest, optimized += newMov)

        case (Mov(src1, Imm(value, litSize), s) ::
            Mov(dst, src2, _) :: rest)
            if (allRealRegs(src1, src2) &&
              src1 == src2) =>
          // Replace immediate value mov with a single mov instruction with QWORD size
          // Moving immediate value to memory location dst
          val newMov = Mov(dst, Imm(value, src2.getSize), s)
          processInstructions(rest, optimized += newMov)

        case (Mov(dst, src, _) :: rest) if dst == src =>
          // Remove identity moves (e.g., mov r1, r1)
          processInstructions(rest, optimized)

        case (Mov(dst1, src1, s) :: Mov(dst2, src2, _) :: rest)
            if dst1 == dst2 && src1 == src2 =>
          // Remove redundant mov instructions (e.g., mov r1, r2; mov r1, r2)
          processInstructions(rest, optimized += Mov(dst1, src1, s))

        case (Add(dst, Imm(0, _), _) :: rest) =>
          // Remove add r1, 0 (has no effect)
          processInstructions(rest, optimized)

        // Inc will not set the carry flag
        case (Add(dst, Imm(1, _), _) :: rest) if allRealRegs(dst) =>
          // Remove [add r1, 1] with [inc r1]
          val newInstr = Inc(dst.asInstanceOf[RealReg])
          processInstructions(rest, optimized += newInstr)

        case (Sub(dst, Imm(0, _)) :: rest) =>
          // Remove sub r1, 0 (has no effect)
          processInstructions(rest, optimized)

        case (Sub(dst, Imm(1, _)) :: rest) if allRealRegs(dst) =>
          // Change [sub r1, 1] with [dec r1]
          val newInstr = Dec(dst.asInstanceOf[RealReg])
          processInstructions(rest, optimized += newInstr)

        case (And(dst, Imm(-1, _)) :: rest) =>
          // Remove and r1, -1 (has no effect)
          processInstructions(rest, optimized)

        case (Or(dst, Imm(0, _)) :: rest) =>
          // Remove or r1, 0 (has no effect)
          processInstructions(rest, optimized)

        case (Xor(dst, Imm(0, _)) :: rest) =>
          // Remove xor r1, 0 (has no effect)
          processInstructions(rest, optimized)

        case (instr :: rest) =>
          processInstructions(rest, optimized += instr)

        case _ =>
          optimized.result()
      }
    }
    val instrPassOne = processInstructions(instrs.toList, List.newBuilder)
    // val passTwo = processInstructionsPushPop(instrPassOne.toList, List.newBuilder)

    instrPassOne.asInstanceOf[Seq[Instr[RealReg]]]
  }

  /** Finds all registers involved in operations such as Add or Sub.
    *
    * @param instrs
    *   A sequence of `Instr` objects to be analyzed.
    * @return
    *   A set of registers involved in operations.
    */
  private def findAllOperatedRegs(instrs: Seq[Instr[RealReg]]): Set[RealReg] = {
    instrs.foldLeft(Set.empty[RealReg]) { (acc, instr) =>
      instr match {
        case Add(dst, _, _) if dst.isInstanceOf[RealReg] =>
          acc + dst.asInstanceOf[RealReg]
        case Sub(dst, _) if dst.isInstanceOf[RealReg] =>
          acc + dst.asInstanceOf[RealReg]
        case _ =>
          acc
      }
    }
  }

  /** Finds all used labels in a sequence of instructions.
    *
    * @param instrs
    *   A sequence of instructions of type `Instr[RealReg]`.
    * @return
    *   A set of labels of type `Label[RealReg]` that are used in the given
    *   instructions.
    */
  private def findAllUsedLabels(
      instrs: Seq[Instr[RealReg]]
  ): Set[Label[RealReg]] =
    instrs.collect { case instr: Jump[RealReg] =>
      instr.label
    }.toSet

  /** Checks if all provided registers are instances of `RealReg`.
    *
    * @param regs
    *   A variable number of `Reg` objects to be checked.
    * @return
    *   `true` if all provided registers are instances of `RealReg`, otherwise
    *   `false`.
    */
  private def allRealRegs(regs: Any*): Boolean = {
    regs.forall(_.isInstanceOf[RealReg])
  }
}
