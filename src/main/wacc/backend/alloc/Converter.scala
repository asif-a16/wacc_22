package wacc.backend

import Instr._
import wacc.backend.RealReg.RAX
import wacc.backend.Operand.MType
import wacc.backend.Operand.MemoryBaseIndex

/** Extension method for the `Instr[GenericReg]` class that provides a method to
  * map instructions with generic registers to instructions with real registers.
  */
extension (instr: Instr[GenericReg]) {

  /** Maps the instruction's generic registers to real registers using the
    * provided function.
    *
    * @param f
    *   A function that maps a `GenericReg` to a `RealReg`.
    * @return
    *   An instruction with real registers.
    */
  def mapToRealReg(f: GenericReg => Dst[RealReg]): Seq[Instr[RealReg]] = {

    /** Maps an operand with generic registers to an operand with real
      * registers.
      *
      * @param op
      *   The operand with generic registers.
      * @return
      *   The operand with real registers.
      */
    def mapOperand(
        op: Operand[GenericReg]
    ): (Seq[Instr[RealReg]], Operand[RealReg]) = op match {
      case Operand.Imm(value, _) => (Nil, Operand.Imm[RealReg](value))
      case reg: GenericReg => (Nil, f(reg))
      case mem: MemoryOperand[GenericReg] =>
        mapMemoryOperand(mem)
          .asInstanceOf[(Seq[Instr[RealReg]], Dst[RealReg])]
      case _ => throw Exception("Operand not implemented")
    }

    /** Maps a destination operand with generic registers to a destination
      * operand with real registers.
      *
      * @param dst
      *   The destination operand with generic registers.
      * @return
      *   The destination operand with real registers.
      */
    def mapDst(dst: Dst[GenericReg]): Dst[RealReg] =
      dst match {
        case reg: GenericReg => f(reg)
        case mem: MemoryOperand[GenericReg] =>
          mapMemoryOperand(mem)
            .asInstanceOf[(Seq[Instr[RealReg]], Dst[RealReg])]._2
      }

    /** Maps a memory operand with generic registers to a memory operand with
      * real registers.
      *
      * @param mem
      *   The memory operand with generic registers.
      * @return
      *   The memory operand with real registers.
      */
    def mapMemoryOperand(
        mem: MemoryOperand[GenericReg]
    ): (Seq[Instr[RealReg]], MemoryOperand[RealReg]) = mem match {
      case Operand.MemoryBase(base, offset) =>
        val dst = f(base.asInstanceOf[GenericReg]).forceSize(Size.QWORD)
        val (instrs, realDst) = dst match {
          case reg: RealReg => (Nil, reg)
          case _ => (Seq(Mov(RAX(), dst)), RAX())
        }

        (instrs, Operand.MemoryBase(
          realDst,
          offset.map {
            case Left(imm)    => Left(Operand.Imm[RealReg](imm.value))
            case Right(label) => Right(label.asInstanceOf[Label[RealReg]])
          }
        ))
      case MType(inner) => 
        val (instrs, realInner) = mapMemoryOperand(inner)
        (instrs, MType(realInner))
      case MemoryBaseIndex(base, index, scale, offset) => 
        throw Exception("MemoryBaseIndex not implemented")
    }

    def mapBinaryInstr(
        instr: BinOp[GenericReg],
        cons: (Dst[RealReg], Operand[RealReg]) => BinOp[RealReg]
    ): Seq[Instr[RealReg]] = {
      val (srcInstrs, src) = mapOperand(instr.s)
      val dst = mapDst(instr.d)
      srcInstrs :+ cons(dst, src)
    }

    def mapUnaryInstr(
        instr: UnOp[GenericReg],
        cons: Dst[RealReg] => UnOp[RealReg]
    ): Seq[Instr[RealReg]] = {
      Seq(cons(mapDst(instr.d)))
    }

    // Match and map the instruction based on its type
    instr match {
      case Mov(dest, src, force) =>
        val realDest = mapDst(dest)
        val (instrs, msrc) = mapOperand(src)
        val (extra, source) = (realDest, msrc) match {
          case (_: MemoryOperand[RealReg], ms: MemoryOperand[RealReg]) =>
            (Seq(Mov(RAX(), ms)), RAX())
          case _ => (Nil, msrc)
        }
        force match {
          case Some(s) =>
            instrs ++ extra :+ Mov(realDest.forceSize(s), source)
          case None =>
            if (
              realDest.getSize > source.getSize
              && realDest.getSize == Size.QWORD
            ) instrs ++ extra :+ Mov(realDest.forceSize(Size.DWORD), source)
            else instrs ++ extra :+ Mov(realDest, source)
        }
      case Push(src) =>
        val (instrs, realSrc) = mapOperand(src)
        instrs :+ Push(realSrc)
      case Pop(dest) => Seq(Pop(mapDst(dest)))
      case Lea(dest, src) =>
        val realDest = mapDst(dest)
        val (instrs, realSrc) = mapMemoryOperand(src)
        instrs :+ Lea(realDest, realSrc)
      case x: Add[GenericReg]  => mapBinaryInstr(x, Add(_, _))
      case x: Sub[GenericReg]  => mapBinaryInstr(x, Sub(_, _))
      case x: IMul[GenericReg] => mapBinaryInstr(x, IMul(_, _))
      case IDiv(src, ctl) =>
        val (instrs, realSrc) = mapOperand(src)
        instrs :+ IDiv(realSrc, mapDst(ctl))
      case x: And[GenericReg] => mapBinaryInstr(x, And(_, _))
      case x: Or[GenericReg]  => mapBinaryInstr(x, Or(_, _))
      case x: Xor[GenericReg] => mapBinaryInstr(x, Xor(_, _))
      case x: Not[GenericReg] => mapUnaryInstr(x, Not(_))
      case x: Neg[GenericReg] => mapUnaryInstr(x, Neg(_))
      case x: Shl[GenericReg] => mapBinaryInstr(x, Shl(_, _))
      case x: Shr[GenericReg] => mapBinaryInstr(x, Shr(_, _))
      case Cmp(op1, op2) =>
        val (instr1, realOp1) = mapOperand(op1)
        val (instr2, realOp2) = mapOperand(op2)
        instr1 ++ instr2 :+ Cmp(realOp1, realOp2)
      case Test(op1, op2) =>
        val (instr1, realOp1) = mapOperand(op1)
        val (instr2, realOp2) = mapOperand(op2)
        instr1 ++ instr2 :+ Test(realOp1, realOp2)
      case Sete(dest) => Seq(Sete(mapDst(dest)))
      case Setz(dest) => Seq(Setz(mapDst(dest)))
      case x => x.asInstanceOf[Instr[RealReg]] :: Nil 
    }
  }
}
