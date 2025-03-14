package wacc.backend

import Instr._
import wacc.backend.Operand.MType
import wacc.backend.Operand.MemoryBaseIndex
import wacc.backend.RealReg.RAX
import wacc.backend.RealReg.R11
import wacc.backend.RealReg.R9
import wacc.util.min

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
  def mapToRealReg(f: GenericReg => Operand[RealReg]): Seq[Instr[RealReg]] = {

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
      case reg: GenericReg       => (Nil, f(reg))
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
    def mapDst(dst: Dst[GenericReg]): (Seq[Instr[RealReg]], Dst[RealReg]) =
      dst match {
        case reg: GenericReg => (Nil, f(reg).asInstanceOf[Dst[RealReg]])
        case mem: MemoryOperand[GenericReg] =>
          mapMemoryOperand(mem)
            .asInstanceOf[(Seq[Instr[RealReg]], Dst[RealReg])]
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
        val dst = f(base.asInstanceOf[GenericReg])
          .asInstanceOf[Dst[RealReg]]
          .forceSize(Size.QWORD)
        val (instrs, realDst) = dst match {
          case reg: RealReg              => (Nil, reg)
          case m: MemoryOperand[RealReg] => (Seq(Mov(R11(), m)), R11())
        }

        (
          instrs,
          Operand.MemoryBase(
            realDst,
            offset.map {
              case Left(imm)    => Left(Operand.Imm[RealReg](imm.value))
              case Right(label) => Right(label.asInstanceOf[Label[RealReg]])
            }
          )
        )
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
      val (dstInstrs, dst) = mapDst(instr.d)
      dst match {
        case dst: MemoryOperand[RealReg] =>
          dstInstrs ++ srcInstrs :+ Mov(RAX(), dst) :+ cons(RAX(), src) :+ Mov(
            dst,
            RAX()
          )
        case d => dstInstrs ++ srcInstrs :+ cons(d, src)
      }
    }

    def mapCompareInstr(
        instr: Compare[GenericReg],
        cons: (Operand[RealReg], Operand[RealReg]) => Compare[RealReg]
    ): Seq[Instr[RealReg]] = {
      val (srcInstrs1, src1) = mapOperand(instr.fst)
      val (srcInstrs2, src2) = mapOperand(instr.snd)
      val size = min(src1.getSize, src2.getSize)
      val (extra1, s1) = src1 match {
        case mem: MemoryOperand[RealReg] =>
          (Seq(Mov(RAX(size), mem, Some(size))), RAX(size))
        case _ => (Nil, src1)
      }
      val (extra2, s2) = src2 match {
        case mem: MemoryOperand[RealReg] =>
          (Seq(Mov(R9(size), mem, Some(size))), R9(size))
        case _ => (Nil, src2)
      }
      srcInstrs1 ++ srcInstrs2 ++ extra1 ++ extra2 :+ cons(
        s1 match {
          case x: Dst[RealReg] => x.forceSize(size)
          case x               => x
        },
        s2 match {
          case x: Dst[RealReg] => x.forceSize(size)
          case x               => x
        }
      )
    }

    def mapUnaryInstr(
        instr: UnOp[GenericReg],
        cons: Dst[RealReg] => UnOp[RealReg]
    ): Seq[Instr[RealReg]] = {
      val (instrs, dst) = mapDst(instr.d)
      instrs :+ cons(dst)
    }

    def mapFlagInstr(
        d: Dst[GenericReg],
        cons: Dst[RealReg] => Flag[RealReg]
    ): Seq[Instr[RealReg]] = {
      val (instrs, dst) = mapDst(d)
      instrs :+ cons(dst)
    }

    // Match and map the instruction based on its type
    instr match {
      case Mov(dest, src, force) =>
        val (instrs2, realDest) = mapDst(dest)
        val (instrs, msrc) = mapOperand(src)
        val (extra, source) = (realDest, msrc) match {
          case (_: MemoryOperand[RealReg], ms: MemoryOperand[RealReg]) =>
            (Seq(Mov(RAX(), ms, force)), RAX())
          case _ => (Nil, msrc)
        }
        force match {
          case Some(s) =>
            instrs ++ instrs2 ++ extra :+ Mov(realDest.forceSize(s), source)
          case None =>
            if (
              realDest.getSize > source.getSize
              && realDest.getSize == Size.QWORD
            )
              instrs ++ instrs2 ++ extra :+ Mov(
                realDest.forceSize(Size.DWORD),
                source
              )
            else instrs ++ instrs2 ++ extra :+ Mov(realDest, source)
        }
      case Push(src) =>
        val (instrs, realSrc) = mapOperand(src)
        instrs :+ Push(realSrc)
      case Pop(dest) =>
        val (instrs, realDest) = mapDst(dest)
        instrs :+ Pop(realDest)
      case Lea(dest, src) =>
        val (instrs, realSrc) = mapMemoryOperand(src)
        val (instrs2, realDest) = mapDst(dest)
        instrs ++ instrs2 :+ Lea(RAX(Size.QWORD), realSrc) :+ Mov(
          realDest.forceSize(Size.QWORD),
          RAX(Size.QWORD),
          Some(Size.QWORD)
        )
      case x: Add[GenericReg]  => mapBinaryInstr(x, Add(_, _))
      case x: Sub[GenericReg]  => mapBinaryInstr(x, Sub(_, _))
      case x: IMul[GenericReg] => mapBinaryInstr(x, IMul(_, _))
      case IDiv(src, ctl) =>
        val (instrs, realSrc) = mapOperand(src)
        val (_, realCtl) = mapDst(ctl)
        instrs :+ IDiv(realSrc, realCtl)
      case x: And[GenericReg]  => mapBinaryInstr(x, And(_, _))
      case x: Or[GenericReg]   => mapBinaryInstr(x, Or(_, _))
      case x: Xor[GenericReg]  => mapBinaryInstr(x, Xor(_, _))
      case x: Not[GenericReg]  => mapUnaryInstr(x, Not(_))
      case x: Neg[GenericReg]  => mapUnaryInstr(x, Neg(_))
      case x: Shl[GenericReg]  => mapBinaryInstr(x, Shl(_, _))
      case x: Shr[GenericReg]  => mapBinaryInstr(x, Shr(_, _))
      case x: Cmp[GenericReg]  => mapCompareInstr(x, Cmp(_, _))
      case x: Test[GenericReg] => mapCompareInstr(x, Test(_, _))
      case Sete(dest)          => mapFlagInstr(dest, Sete(_))
      case Setne(dest)         => mapFlagInstr(dest, Setne(_))
      case Setg(dest)          => mapFlagInstr(dest, Setg(_))
      case Setl(dest)          => mapFlagInstr(dest, Setl(_))
      case Setge(dest)         => mapFlagInstr(dest, Setge(_))
      case Setle(dest)         => mapFlagInstr(dest, Setle(_))
      case Setz(dest)          => mapFlagInstr(dest, Setz(_))
      case x                   => x.asInstanceOf[Instr[RealReg]] :: Nil
    }
  }
}
