package wacc.backend.optimisation

import wacc.backend._
import wacc.backend.Instr._
import wacc.backend.Size._
import wacc.backend.PrettyPrinter._
import wacc.backend.RealReg.areEqual
import wacc.backend.RealReg.getType
import wacc.backend.Operand._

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

    @scala.annotation.tailrec
    def processInstructionsPushPop(
        remaining: List[Instr[?]],
        optimized: mutable.Builder[Instr[?], List[Instr[?]]]
    ): List[Instr[?]] = {
      remaining match {

        case (Push(reg) :: rest)
            if (allRealRegs(reg) &&
              Set("rcx", "rdx", "rsi", "rdi", "r8", "r9").contains(
                reg.asInstanceOf[RealReg].regs.head
              )) =>
          // Remove push instructions for caller-save registers
          processInstructionsPushPop(rest, optimized)

        case (Pop(reg) :: rest)
            if (allRealRegs(reg) &&
              Set("rcx", "rdx", "rsi", "rdi", "r8", "r9").contains(
                reg.asInstanceOf[RealReg].regs.head
              )) =>
          // Remove push instructions for caller-save registers
          processInstructionsPushPop(rest, optimized)

        case (instr :: rest) =>
          processInstructionsPushPop(rest, optimized += instr)

        case _ =>
          optimized.result()

      }
    }

    @scala.annotation.tailrec
    def processInstructions(
        remaining: List[Instr[?]],
        optimized: mutable.Builder[Instr[?], List[Instr[?]]]
    ): List[Instr[?]] = {
      remaining match {

        case (Mov(reg1, reg0, _) ::
            Mov(reg3, reg2, _) :: Cmp(r11, r33) :: rest)
            if (allRealRegs(reg0, reg2, r11, r33, reg1, reg3)
              && areEqual(
                reg1.asInstanceOf[RealReg],
                r11.asInstanceOf[RealReg]
              ) &&
              areEqual(
                reg3.asInstanceOf[RealReg],
                r33.asInstanceOf[RealReg]
              )) =>
          // Optimize redundant mov and cmp instructions
          val newCmp = Cmp[RealReg](
            reg0.asInstanceOf[Operand[RealReg]],
            reg2.asInstanceOf[Operand[RealReg]]
          )
          processInstructions(rest, optimized += newCmp)

        // Optimise Multiplications
        case (Mov(reg1, reg0, _) ::
            Mov(reg3, reg2, _) :: IMul(r11, r33) :: rest)
            if (allRealRegs(reg0, reg2, r11, r33, reg1, reg3)
              && areEqual(
                reg1.asInstanceOf[RealReg],
                r33.asInstanceOf[RealReg]
              ) &&
              areEqual(
                reg3.asInstanceOf[RealReg],
                r11.asInstanceOf[RealReg]
              )) =>
          // Optimize redundant mov and IMul instructions
          if (areEqual(reg0.asInstanceOf[RealReg], r11.asInstanceOf[RealReg])) {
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
              areEqual(
                src1.asInstanceOf[RealReg],
                src2.asInstanceOf[RealReg]
              ) &&
              !operatedRegs.contains(src1.asInstanceOf[RealReg])) =>
          // Replace immediate value mov with a single mov instruction
          val newMov =
            Mov(dst.forceSize(src1.getSize), Imm(value, size), s)
          regsReplaced += (getType(src1.asInstanceOf[RealReg]) -> dst
            .asInstanceOf[RealReg])
          processInstructions(rest, optimized += newMov)

        case (Mov(src1, Imm(value, litSize), s) ::
            Mov(dst, src2, _) :: rest)
            if (src1.isInstanceOf[RealReg] &&
              src2.isInstanceOf[RealReg] &&
              areEqual(
                src1.asInstanceOf[RealReg],
                src2.asInstanceOf[RealReg]
              )) =>
          // Replace immediate value mov with a single mov instruction with QWORD size
          // Moving immediate value to memory location dst
          val newMov = Mov(dst, Imm(value, src2.getSize), s)
          processInstructions(rest, optimized += newMov)

        case (Mov(dst1, src1, s) :: Mov(dst2, src2, _) :: rest)
            if prettyOp1(dst1) == prettyOp1(dst2) && prettyOp1(
              src1
            ) == prettyOp1(src2) =>
          // Remove redundant mov instructions (e.g., mov r1, r2; mov r1, r2)
          processInstructions(rest, optimized += Mov(dst1, src1, s))

        case (Mov(dst, src, _) :: rest) if prettyOp1(dst) == prettyOp1(src) =>
          // Remove identity moves (e.g., mov r1, r1)
          processInstructions(rest, optimized)

        case (Add(dst, Imm(0, _)) :: rest) =>
          // Remove add r1, 0 (has no effect)
          processInstructions(rest, optimized)

        // Inc will not set the carry flag
        case (Add(dst, Imm(1, _)) :: rest) if allRealRegs(dst) =>
          // Remove [add r1, 1] with [inc r1]
          val newInstr = Inc(dst.asInstanceOf[RealReg])
          processInstructions(rest, optimized += newInstr)

        case (Add(dst, src) :: rest) =>
          if (
            allRealRegs(dst) && regsReplaced.contains(
              getType(dst.asInstanceOf[RealReg])
            )
          ) {
            // Replace src with its replacement if it exists
            val newReg = regsReplaced(getType(dst.asInstanceOf[RealReg]))
            val newAdd =
              Add[RealReg](newReg, src.asInstanceOf[Operand[RealReg]])
            processInstructions(rest, optimized += newAdd)
          } else {
            processInstructions(rest, optimized += Add(dst, src))
          }

        case (Sub(dst, Imm(0, _)) :: rest) =>
          // Remove sub r1, 0 (has no effect)
          processInstructions(rest, optimized)

        case (Sub(dst, Imm(1, _)) :: rest) if allRealRegs(dst) =>
          // Remove sub r1, 1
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
    val passTwo =
      processInstructionsPushPop(instrPassOne.toList, List.newBuilder)

    instrPassOne.asInstanceOf[Seq[Instr[RealReg]]]
  }

  /** Finds all registers involved in operations such as Add or Sub.
    *
    * @param instrs
    *   A sequence of `Instr` objects to be analyzed.
    * @return
    *   A set of registers involved in operations.
    */
  def findAllOperatedRegs(instrs: Seq[Instr[?]]): Set[RealReg] = {
    instrs.foldLeft(Set.empty[RealReg]) { (acc, instr) =>
      instr match {
        case Add(dst, _) if dst.isInstanceOf[RealReg] =>
          acc + dst.asInstanceOf[RealReg]
        case Sub(dst, _) if dst.isInstanceOf[RealReg] =>
          acc + dst.asInstanceOf[RealReg]
        case _ =>
          acc
      }
    }
  }

  /** Checks if all provided registers are instances of `RealReg`.
    *
    * @param regs
    *   A variable number of `Reg` objects to be checked.
    * @return
    *   `true` if all provided registers are instances of `RealReg`, otherwise
    *   `false`.
    */
  def allRealRegs(regs: Any*): Boolean = {
    regs.forall(_.isInstanceOf[RealReg])
  }
}
