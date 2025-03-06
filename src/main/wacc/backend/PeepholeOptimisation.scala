package wacc.backend

import wacc.backend.Instr._
import wacc.backend.Size._
import wacc.backend.PrettyPrinter._
import wacc.backend.RealReg.areEqual
import wacc.backend.RealReg.getType
import wacc.backend.Operand._
import scala.collection.mutable

object PeepholeOptimisation {

  /** Performs peephole optimizations on a sequence of `Instr` objects.
    *
    * @param instrs A sequence of `Instr` objects to be optimized.
    * @return A sequence of optimized `Instr` objects.
    */
  def optimize(instrs: Seq[Instr[?]]): Seq[Instr[?]] = {
    val regsReplaced = mutable.Map.empty[String, RealReg]
    
    @scala.annotation.tailrec
    def processInstructions(
      remaining: List[Instr[?]],
      optimized: mutable.Builder[Instr[?], List[Instr[?]]],
      regReplaced: mutable.Map[String, RealReg]
      ): List[Instr[?]] = {
      remaining match {

        case(Mov(reg1, reg0, _) ::
             Mov(reg3, reg2, _) :: Cmp(r11, r33) :: rest) if (allRealRegs(reg0, reg2, r11, r33, reg1, reg3)
              && areEqual(reg1.asInstanceOf[RealReg], r11.asInstanceOf[RealReg]) &&
              areEqual(reg3.asInstanceOf[RealReg], r33.asInstanceOf[RealReg])) =>
          // Optimize redundant mov and cmp instructions
          val newCmp = Cmp[RealReg](reg0.asInstanceOf[Operand[RealReg]], reg2.asInstanceOf[Operand[RealReg]])
          processInstructions(rest, optimized += newCmp, regsReplaced)
        
        case (Mov(src1, Imm(value, _), _) ::
              Mov(dst, src2, _) :: rest) if (allRealRegs(src1, src2, dst) &&
              areEqual(src1.asInstanceOf[RealReg], src2.asInstanceOf[RealReg])
              ) =>
          // Replace immediate value mov with a single mov instruction
          val newMov = Mov(dst.forceSize(src1.getSize), Imm(value, src1.getSize))
          regsReplaced += (getType(src1.asInstanceOf[RealReg]) -> dst.asInstanceOf[RealReg])
          processInstructions(rest, optimized += newMov, regsReplaced)
        
        case (Mov(src1, Imm(value, _), s) ::
              Mov(dst, src2, _) :: rest) if (src1.isInstanceOf[RealReg] && 
              src2.isInstanceOf[RealReg] &&
              areEqual(src1.asInstanceOf[RealReg], src2.asInstanceOf[RealReg])
              ) =>
          // Replace immediate value mov with a single mov instruction with QWORD size
          // Moving immediate value to memory location
          val newMov = Mov(dst, Imm(value, QWORD))
          processInstructions(rest, optimized += newMov, regsReplaced)

        case (Mov(dst1, src1, _) :: Mov(dst2, src2, _) :: rest)
            if prettyOp1(dst1) == prettyOp1(dst2) && prettyOp1(src1) == prettyOp1(src2) =>
          // Remove redundant mov instructions (e.g., mov r1, r2; mov r1, r2)
          processInstructions(rest, optimized, regsReplaced)

        case (Mov(dst, src, _) :: rest) if prettyOp1(dst) == prettyOp1(src) =>
          // Remove identity moves (e.g., mov r1, r1)
          processInstructions(rest, optimized, regsReplaced)

        case (Add(dst, Imm(0, _)) :: rest) =>
          // Remove add r1, 0 (has no effect)
          processInstructions(rest, optimized, regsReplaced)

        case (Add(dst, src) :: rest) =>
          if (allRealRegs(dst) && regsReplaced.contains(getType(dst.asInstanceOf[RealReg]))) {
            // Replace src with its replacement if it exists
            val newReg = regsReplaced(getType(dst.asInstanceOf[RealReg]))
            val newAdd = Add[RealReg](newReg, src.asInstanceOf[Operand[RealReg]])
            processInstructions(rest, optimized += newAdd, regsReplaced)
          } else {
            processInstructions(rest, optimized += Add(dst, src), regsReplaced)
          }

        case (Sub(dst, Imm(0, _)) :: rest) =>
          // Remove sub r1, 0 (has no effect)
          processInstructions(rest, optimized, regsReplaced)

        case (And(dst, Imm(-1, _)) :: rest) =>
          // Remove and r1, -1 (has no effect)
          processInstructions(rest, optimized, regsReplaced)

        case (Or(dst, Imm(0, _)) :: rest) =>
          // Remove or r1, 0 (has no effect)
          processInstructions(rest, optimized, regsReplaced)

        case (Xor(dst, Imm(0, _)) :: rest) =>
          // Remove xor r1, 0 (has no effect)
          processInstructions(rest, optimized, regsReplaced)

        case (instr :: rest) =>
          processInstructions(rest, optimized += instr, regsReplaced)

        case _ =>
          optimized.result()
      }
    }
    val reversedInstrs = instrs.toList
    val optimizedReversed = processInstructions(reversedInstrs, List.newBuilder, regsReplaced)
    
    optimizedReversed
  }

  /** Checks if all provided registers are instances of `RealReg`.
    *
    * @param regs A variable number of `Reg` objects to be checked.
    * @return `true` if all provided registers are instances of `RealReg`, otherwise `false`.
    */
  def allRealRegs(regs: Any*): Boolean = {
    regs.forall(_.isInstanceOf[RealReg])
  }
}
