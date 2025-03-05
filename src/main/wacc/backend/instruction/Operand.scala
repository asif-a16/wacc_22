package wacc.backend

/** Represents an assembly language instruction or operand.
  */
trait ASM[T <: Reg[T]]

/** Represents an operand in an assembly instruction.
  */
sealed trait Operand[T <: Reg[T]] extends ASM[T] {
  def getSize = Size.QWORD
}

/** A sealed trait representing a destination operand in the instruction set.
  *
  * @tparam T
  *   the type of register that extends the `Reg` trait.
  */
trait Dst[T <: Reg[T]] extends Operand[T] {

  /** Forces the size of the instruction to the specified size.
    *
    * @param size
    *   The size to force the instruction to.
    * @return
    *   The instruction with the forced size.
    */
  def forceSize(size: Size) = this
}

/** Represents a memory operand in an assembly instruction.
  */
sealed trait MemoryOperand[T <: Reg[T]] extends Operand[T] {
  override def getSize: Size = Size.QWORD
}

object Operand {

  /** Represents an immediate value operand.
    * @param value
    *   The immediate value.
    */
  case class Imm[T <: Reg[T]](value: Int, size: Size = Size.DWORD)
      extends Operand[T] {
    override def getSize: Size = size
  }

  /** Represents a memory type with a specific type string and an inner memory
    * operand.
    *
    * @param t
    *   the type string representing the memory type
    * @param inner
    *   the inner memory operand
    */
  case class MType[T <: Reg[T]](inner: MemoryOperand[T])
      extends MemoryOperand[T]
      with Dst[T]

  /** Represents a memory address operand.
    * @param address
    *   The memory address.
    */
  case class Memory[T <: Reg[T]](address: Int)
      extends MemoryOperand[T]
      with Dst[T]

  /** Represents a memory address operand with a label.
    * @param label
    *   The label.
    */
  case class MemoryLabel[T <: Reg[T]](label: Instr.Label[T])
      extends MemoryOperand[T]
      with Dst[T]

  /** Represents a memory operand with a base register and optional offset.
    * @param base
    *   The base register.
    * @param offset
    *   The optional offset.
    */
  case class MemoryBase[T <: Reg[T]](
      base: Reg[T],
      offset: Option[Either[Imm[T], Instr.Label[T]]]
  ) extends MemoryOperand[T] with Dst[T]

  /** The `MemoryBase` object provides factory methods to create instances of
    * `MemoryBase`.
    */
  object MemoryBase {

    /** Creates a MemoryBase instance with the given base register and no
      * offset.
      *
      * @param base
      *   the base register to be used for the MemoryBase
      * @return
      *   a MemoryBase instance with the specified base register and no offset
      */
    def apply[T <: Reg[T]](base: T): MemoryBase[T] = MemoryBase(base, None)

    /** Creates a `MemoryBase` instance with a base register and an immediate
      * offset.
      *
      * @param base
      *   The base register.
      * @param offset
      *   The immediate offset.
      * @return
      *   A `MemoryBase` instance.
      */
    def apply[T <: Reg[T]](base: Reg[T], offset: Imm[T]): MemoryBase[T] =
      MemoryBase(base, Some(Left(offset)))

    /** Creates a `MemoryBase` instance with a base register and a label offset.
      *
      * @param base
      *   The base register.
      * @param offset
      *   The label offset.
      * @return
      *   A `MemoryBase` instance.
      */
    def apply[T <: Reg[T]](base: T, offset: Instr.Label[T]): MemoryBase[T] =
      MemoryBase(base, Some(Right(offset)))
  }

  /** Represents a memory operand with a base register, index register, scale,
    * and optional offset.
    * @param base
    *   The base register.
    * @param index
    *   The index register.
    * @param scale
    *   The scale factor.
    * @param offset
    *   The optional offset.
    */
  case class MemoryBaseIndex[T <: Reg[T]](
      base: T,
      index: T,
      scale: Imm[T] = Imm[T](1),
      offset: Option[Either[Imm[T], Instr.Label[T]]] = None
  ) extends MemoryOperand[T] with Dst[T]
}
