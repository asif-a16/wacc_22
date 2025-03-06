package wacc.backend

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
  def mapToRealReg(f: GenericReg => RealReg): Instr[RealReg] = {

    /** Maps an operand with generic registers to an operand with real
      * registers.
      *
      * @param op
      *   The operand with generic registers.
      * @return
      *   The operand with real registers.
      */
    def mapOperand(op: Operand[GenericReg]): Operand[RealReg] = op match {
      case reg: GenericReg                => f(reg)
      case Operand.Imm(value, _)          => Operand.Imm[RealReg](value)
      case mem: MemoryOperand[GenericReg] => mapMemoryOperand(mem)
      case _                              => op.asInstanceOf[Operand[RealReg]]
    }

    /** Maps a destination operand with generic registers to a destination
      * operand with real registers.
      *
      * @param dst
      *   The destination operand with generic registers.
      * @return
      *   The destination operand with real registers.
      */
    def mapDst(dst: Dst[GenericReg]): Dst[RealReg] = dst match {
      case reg: GenericReg => f(reg)
      case mem: MemoryOperand[GenericReg] =>
        mapMemoryOperand(mem).asInstanceOf[Dst[RealReg]]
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
    ): MemoryOperand[RealReg] = mem match {
      case Operand.MemoryBase(base, offset) =>
        Operand.MemoryBase(
          f(base.asInstanceOf[GenericReg]).forceSize(Size.QWORD),
          offset.map {
            case Left(imm)    => Left(Operand.Imm[RealReg](imm.value))
            case Right(label) => Right(label.asInstanceOf[Instr.Label[RealReg]])
          }
        )
      case Operand.MemoryBaseIndex(base, index, scale, offset) =>
        Operand.MemoryBaseIndex(
          f(base.asInstanceOf[GenericReg]).forceSize(Size.QWORD),
          f(index.asInstanceOf[GenericReg]).forceSize(Size.QWORD),
          Operand.Imm[RealReg](scale.value),
          offset.map {
            case Left(imm)    => Left(Operand.Imm[RealReg](imm.value))
            case Right(label) => Right(label.asInstanceOf[Instr.Label[RealReg]])
          }
        )
      case Operand.MType(inner) => Operand.MType(mapMemoryOperand(inner))
    }

    // Match and map the instruction based on its type
    instr match {
      case Instr.Mov(dest, src, force) =>
        val realDest = mapDst(dest)
        val realSrc = mapOperand(src)
        force match {
          case Some(s) => Instr.Mov(realDest.forceSize(s), realSrc)
          case None =>
            if (
              realDest.getSize > realSrc.getSize
              && realDest.getSize == Size.QWORD
            ) Instr.Mov(realDest.forceSize(Size.DWORD), realSrc)
            else Instr.Mov(realDest, realSrc)
        }
      case Instr.Push(src) => Instr.Push(mapOperand(src))
      case Instr.Pop(dest) => Instr.Pop(mapDst(dest))
      case Instr.Lea(dest, src) =>
        Instr.Lea(mapDst(dest), mapMemoryOperand(src))
      case Instr.Add(dest, src) =>
        Instr.Add(mapDst(dest), mapOperand(src))
      case Instr.Sub(dest, src) =>
        Instr.Sub(mapDst(dest), mapOperand(src))
      case Instr.IMul(dst, src) =>
        Instr.IMul(
          mapDst(dst),
          mapOperand(src)
        )
      case Instr.IDiv(src, dst) => Instr.IDiv(mapOperand(src), mapDst(dst))
      case Instr.And(dest, src) =>
        Instr.And(mapDst(dest), mapOperand(src))
      case Instr.Or(dest, src) =>
        Instr.Or(mapDst(dest), mapOperand(src))
      case Instr.Xor(dest, src) =>
        Instr.Xor(mapDst(dest), mapOperand(src))
      case Instr.Not(dest) => Instr.Not(mapDst(dest))
      case Instr.Neg(dest) => Instr.Neg(mapDst(dest))
      case Instr.Shl(dest, count) =>
        Instr.Shl(mapDst(dest), mapOperand(count))
      case Instr.Shr(dest, count) =>
        Instr.Shr(mapDst(dest), mapOperand(count))
      case Instr.Cmp(op1, op2)  => Instr.Cmp(mapOperand(op1), mapOperand(op2))
      case Instr.Test(op1, op2) => Instr.Test(mapOperand(op1), mapOperand(op2))
      case Instr.Sete(dest)     => Instr.Sete(mapDst(dest))
      case Instr.Setz(dest)     => Instr.Setz(mapDst(dest))
      case _                    => instr.asInstanceOf[Instr[RealReg]]
    }

  }
}
