package wacc.backend

import wacc.backend.Operand.MemoryBase
import wacc.backend.Operand.MemoryBaseIndex

/** Represents an assembly language instruction or operand.
  */
sealed trait ASM[T <: Reg[T]] {
  def toAsm: String
}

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
sealed trait Dst[T <: Reg[T]] extends Operand[T] {

  /** Forces the size of the instruction to the specified size.
    *
    * @param size
    *   The size to force the instruction to.
    * @return
    *   The instruction with the forced size.
    */
  def forceSize(size: Size) = this
}

/** Represents a register in the instruction set.
  *
  * @tparam T
  *   the type of the register
  */
sealed trait Reg[T <: Reg[T]] extends Dst[T]

/** Represents a generic register.
  */
abstract class GenericReg(val size: Size) extends Reg[GenericReg] {
  def asEdge: (GenericReg, Size) = (this, size)
  override def getSize: Size = size
}

/** An abstract class representing a mapped generic register.
  *
  * @param toAsm
  *   A string representation of the register in assembly language.
  * @param realReg
  *   The real register associated with this mapped generic register.
  */
class MappedGenericReg(size: Size, val realReg: Size => RealReg)
    extends GenericReg(size) {
  def reg = realReg(size)
  override def toAsm: String = reg.toAsm
}

/** The `GenericReg` object contains various case classes and objects that
  * represent different types of generic registers. These registers are used in
  * assembly language programming and are mapped to specific real registers with
  * different sizes.
  */
object GenericReg {
  import RealReg._
  import Size._

  /** Represents a generic register with a given identifier.
    * @param id
    *   The identifier of the generic register.
    */
  case class Generic(val id: Int, s: Size = QWORD) extends GenericReg(s) {
    override def forceSize(size: Size): Generic = Generic(id, size)
    override def toAsm: String = s"r$id:$s"
    // s"R$id-$s"
  }

  /** Represents the `rax` return register with a specified size.
    * @param size
    *   The size of the register, default is `QWORD`.
    */
  case class Return(override val size: Size = QWORD)
      extends MappedGenericReg(size, RAX(_))

  /** Represents the `rdx` register used in division operations with a specified
    * size.
    * @param size
    *   The size of the register, default is `QWORD`.
    */
  case class Remainder(override val size: Size = QWORD)
      extends MappedGenericReg(size, RDX(_))

  /** Represents the `rbp` base pointer register with a specified size.
    * @param size
    *   The size of the register, default is `QWORD`.
    */
  case class BasePointer(override val size: Size = QWORD)
      extends MappedGenericReg(size, RBP(_))

  /** Represents the `rsp` stack pointer register with a specified size.
    * @param size
    *   The size of the register, default is `QWORD`.
    */
  case class StackPointer(override val size: Size = QWORD)
      extends MappedGenericReg(size, RSP(_))

  /** Represents the `rdi` destination index register with a specified size.
    * @param size
    *   The size of the register, default is `QWORD`.
    */
  case class DestinationIndex(override val size: Size = QWORD)
      extends MappedGenericReg(size, RDI(_))

  /** Represents the `rip` instruction pointer register with a specified size.
    * @param size
    *   The size of the register, default is `QWORD`.
    */
  case class InstructionPointer(override val size: Size = QWORD)
      extends MappedGenericReg(size, RIP(_))

  /** Represents a source pointer in the instruction set.
    *
    * @param size
    *   The size of the source pointer, defaulting to QWORD.
    */
  case class SourcePointer(override val size: Size = QWORD)
      extends MappedGenericReg(size, RSI(_))

  /** Represents a temporary register Temp9 with a specified size.
    *
    * @param size
    *   The size of the register, default is QWORD.
    */
  case class Temp9(override val size: Size = QWORD)
      extends MappedGenericReg(size, R9(_))

  /** Represents a temporary register Temp10 with a specified size.
    *
    * @param size
    *   The size of the register, default is QWORD.
    */
  case class Temp10(override val size: Size = QWORD)
      extends MappedGenericReg(size, R10(_))
}

/** Enumeration representing different sizes with their corresponding integer
  * values.
  *
  * @param size
  *   The integer value representing the size.
  */
enum Size(val size: Int) {

  /** Quad word (64 bits)
    */
  case QWORD extends Size(8)

  /** Double word (32 bits)
    */
  case DWORD extends Size(4)

  /** Word (16 bits)
    */
  case WORD extends Size(2)

  /** Byte (8 bits)
    */
  case BYTE extends Size(1)

  /** Converts the size to its corresponding bit value.
    *
    * @return
    *   The size in bits.
    */
  def toBytes: Int = this match {
    case QWORD => 8
    case DWORD => 4
    case WORD  => 2
    case BYTE  => 1
  }
}

/** The `Size` object provides an implicit `Ordering` for the `Size` type.
  *
  * This allows instances of `Size` to be compared and sorted based on their
  * `size` property.
  *
  * The `Ordering` is defined using the `Ordering.by` method, which takes a
  * function that extracts the value to be used for comparison. In this case, it
  * extracts the `size` property.
  *
  * Example usage:
  * {{{
  *   val sizes: List[Size] = List(size1, size2, size3)
  *   val sortedSizes = sizes.sorted
  * }}}
  */
object Size {
  given Ordering[Size] = Ordering.by(_.size)
}

/** Extension methods for the `Size` enum to provide comparison operators.
  *
  * @param size
  *   the `Size` instance on which the extension methods are invoked.
  */
extension (size: Size) {

  /** Checks if the current `Size` instance is greater than the specified
    * `other` `Size` instance.
    *
    * The comparison is based on the ordinal values of the `Size` instances.
    *
    * @param other
    *   the `Size` instance to compare with.
    * @return
    *   `true` if the current `Size` instance is greater than the `other` `Size`
    *   instance, `false` otherwise.
    */
  def >(other: Size): Boolean = size.size > other.size

  /** Checks if the current `Size` instance is less than the specified `other`
    * `Size` instance.
    *
    * The comparison is based on the ordinal values of the `Size` instances.
    *
    * @param other
    *   the `Size` instance to compare with.
    * @return
    *   `true` if the current `Size` instance is less than the `other` `Size`
    *   instance, `false` otherwise.
    */
  def <(other: Size): Boolean = size.size < other.size

  /** Converts the size of the instruction to its corresponding assembly
    * language representation.
    *
    * @return
    *   A string representing the size in assembly language.
    *   - "qword" for 64-bit (QWORD)
    *   - "dword" for 32-bit (DWORD)
    *   - "word" for 16-bit (WORD)
    *   - "byte" for 8-bit (BYTE)
    */
  def toAsm: String = size match {
    case Size.QWORD => "qword"
    case Size.DWORD => "dword"
    case Size.WORD  => "word"
    case Size.BYTE  => "byte"
  }
}

/** Represents a real register.
  *
  * @param toAsm
  *   the assembly representation of the register
  */
class RealReg(val size: Size, val regs: String*) extends Reg[RealReg] {
  override def toAsm: String = regs(size.ordinal)
  override def forceSize(s: Size): RealReg = RealReg(s, regs*)
  override def getSize = size
}

object RealReg {

  /** Represents the base pointer register (RBP).
    *
    * @param s
    *   The size of the register.
    */
  case class RBP(s: Size) extends RealReg(s, "rbp", "ebp", "bp", "bpl")

  /** Represents the stack pointer register (RSP).
    *
    * @param s
    *   The size of the register.
    */
  case class RSP(s: Size) extends RealReg(s, "rsp", "esp", "sp", "spl")

  /** Represents the source index register (RSI).
    *
    * @param s
    *   The size of the register.
    */
  case class RSI(s: Size) extends RealReg(s, "rsi", "esi", "si", "sil")

  /** Represents the destination index register (RDI).
    *
    * @param s
    *   The size of the register.
    */
  case class RDI(s: Size) extends RealReg(s, "rdi", "edi", "di", "dil")

  /** Represents the instruction pointer register (RIP).
    *
    * @param s
    *   The size of the register.
    */
  case class RIP(s: Size) extends RealReg(s, "rip", "eip", "ip", "ipl")

  /** Represents the data register (RDX).
    *
    * @param s
    *   The size of the register.
    */
  case class RDX(s: Size) extends RealReg(s, "rdx", "edx", "dx", "dl")

  /** Represents the accumulator register (RAX).
    *
    * @param s
    *   The size of the register.
    */
  case class RAX(s: Size) extends RealReg(s, "rax", "eax", "ax", "al")

  /** Represents the base register (RBX).
    *
    * @param s
    *   The size of the register.
    */
  case class RBX(s: Size) extends RealReg(s, "rbx", "ebx", "bx", "bl")

  /** Represents the count register (RCX).
    *
    * @param s
    *   The size of the register.
    */
  case class RCX(s: Size) extends RealReg(s, "rcx", "ecx", "cx", "cl")

  /** Represents the R8 register in the x86-64 architecture.
    *
    * @param s
    *   The size of the register.
    */
  case class R8(s: Size) extends RealReg(s, "r8", "r8d", "r8w", "r8b")

  /** Represents the R9 register in the x86-64 architecture.
    *
    * @param s
    *   The size of the register.
    */
  case class R9(s: Size) extends RealReg(s, "r9", "r9d", "r9w", "r9b")

  /** Represents the R10 register in the x86-64 architecture.
    *
    * @param s
    *   The size of the register.
    */
  case class R10(s: Size) extends RealReg(s, "r10", "r10d", "r10w", "r10b")

  /** Represents the R11 register in the x86-64 architecture.
    *
    * @param s
    *   The size of the register.
    */
  case class R11(s: Size) extends RealReg(s, "r11", "r11d", "r11w", "r11b")

  /** Represents the R12 register in the x86-64 architecture.
    *
    * @param s
    *   The size of the register.
    */
  case class R12(s: Size) extends RealReg(s, "r12", "r12d", "r12w", "r12b")

  /** Represents the R13 register in the x86-64 architecture.
    *
    * @param s
    *   The size of the register.
    */
  case class R13(s: Size) extends RealReg(s, "r13", "r13d", "r13w", "r13b")

  /** Represents the R14 register in the x86-64 architecture.
    *
    * @param s
    *   The size of the register.
    */
  case class R14(s: Size) extends RealReg(s, "r14", "r14d", "r14w", "r14b")

  /** Represents the R15 register in the x86-64 architecture.
    *
    * @param s
    *   The size of the register.
    */
  case class R15(s: Size) extends RealReg(s, "r15", "r15d", "r15w", "r15b")

  /** Checks if two registers are equal regardless of their size.
    *
    * @param reg1
    *   The first register.
    * @param reg2
    *   The second register.
    * @return
    *   `true` if the registers are equal regardless of their size, `false`
    *   otherwise.
    */
  def areEqual(reg1: RealReg, reg2: RealReg): Boolean = {
    getType(reg1) == getType(reg2)
  }

  /**
   * Retrieves the type of the given register.
   *
   * @param reg1 The register from which to get the type.
   * @return The type of the first register in the list of registers.
   */
  def getType(reg1: RealReg): String = reg1.regs.head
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
  case class Imm[T <: Reg[T]](value: Int, size: Size = Size.DWORD) extends Operand[T] {
    override def toAsm: String = value.toString()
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
      with Dst[T] {
    override def toAsm: String = s"${inner.toAsm}"
  }

  /** Object MType contains methods for generating assembly code for operations
    * involving operands.
    */
  object MType {

    /** Generates assembly code for operations involving two operands.
      *
      * @param dest
      *   The destination operand.
      * @param src
      *   The source operand.
      * @tparam T
      *   The type of the operands.
      * @return
      *   A string representing the assembly code for the operation.
      */
    def opersAsm[T <: Reg[T]](dest: Operand[T], src: Operand[T]): String =
      (dest, src) match {
        case (MType(inner), src: Reg[T]) =>
          s"${src.getSize.toAsm} ptr ${dest.toAsm}, ${src.toAsm}"
        case (MType(inner), src: Imm[T]) =>
          s"${src.getSize.toAsm} ptr ${dest.toAsm}, ${src.toAsm}"
        case (dst: Reg[T], MType(inner)) =>
          s"${dst.toAsm}, ${dst.getSize.toAsm} ptr ${inner.toAsm}"
        case _ => s"${dest.toAsm}, ${src.toAsm}"
      }
  }

  /** Represents a memory address operand.
    * @param address
    *   The memory address.
    */
  case class Memory[T <: Reg[T]](address: Int)
      extends MemoryOperand[T]
      with Dst[T] {
    override def toAsm: String = s"[0x${address.toHexString}]"
  }

  /** Represents a memory address operand with a label.
    * @param label
    *   The label.
    */
  case class MemoryLabel[T <: Reg[T]](label: Instr.Label[T])
      extends MemoryOperand[T]
      with Dst[T] {
    override def toAsm: String = s"[${label.name}]"
  }

  // Memory Addressing Modes
  /** Represents a memory operand with a base register and optional offset.
    * @param base
    *   The base register.
    * @param offset
    *   The optional offset.
    */
  case class MemoryBase[T <: Reg[T]](
      base: Reg[T],
      offset: Option[Either[Imm[T], Instr.Label[T]]]
  ) extends MemoryOperand[T]
      with Dst[T] {

    override def toAsm: String = offset match {
      case Some(Left(o))  => s"[${base.toAsm} + ${o.toAsm}]"
      case Some(Right(l)) => s"[${base.toAsm} + ${l.name}]"
      case None           => s"[${base.toAsm}]"
    }
  }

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
  ) extends MemoryOperand[T]
      with Dst[T] {
    override def toAsm: String = {
      val basePart = s"[${base.toAsm} + ${index.toAsm} * ${scale.toAsm}]"
      offset match {
        case Some(Left(o))  => s"$basePart + ${o.toAsm}"
        case Some(Right(l)) => s"$basePart + ${l.toAsm}"
        case None           => basePart
      }
    }
  }
}

// Instrs
/** Represents an assembly instruction.
  */
sealed trait Instr[T <: Reg[T]] extends ASM[T] {
  override def toAsm: String = "  " + asAsm
  def asAsm: String
  val dsts: Seq[Dst[T]] = Nil
  val srcs: Seq[Operand[T]] = Nil

  def srcRegs: Seq[T] = srcs.flatMap {
    case r: T @unchecked  => Seq(r)
    case r: MemoryBase[T] => Seq(r.base.asInstanceOf[T])
    case r: MemoryBaseIndex[T] =>
      Seq(r.base.asInstanceOf[T], r.index.asInstanceOf[T])
    case _ => Seq()
  } ++ dsts.flatMap {
    case r: MemoryBase[T] => Seq(r.base.asInstanceOf[T])
    case r: MemoryBaseIndex[T] =>
      Seq(r.base.asInstanceOf[T], r.index.asInstanceOf[T])
    case _ => Seq()
  }

  def dstRegs: Seq[T] = dsts.collect { case r: T @unchecked =>
    r
  }

  val forcedSize: Option[Size] = None
}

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
      case Operand.Imm(value,_)           => Operand.Imm[RealReg](value)
      case mem: MemoryOperand[GenericReg] => mapMemoryOperand(mem)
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
      case Operand.Memory(address) => Operand.Memory[RealReg](address)
      case Operand.MemoryLabel(label) =>
        Operand.MemoryLabel(label.asInstanceOf[Instr.Label[RealReg]])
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
      case Instr.IMul(src, optDest) =>
        Instr.IMul(
          mapOperand(src),
          optDest.map(mapDst)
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

object Instr {
  import Operand.MType

  /** Represents a label in assembly code.
    * @param name
    *   The name of the label.
    */
  case class Label[T <: Reg[T]](name: String) extends Instr[T] {
    override def toAsm: String = s"$name:"
    override def asAsm: String = toAsm
  }

  // Data Movement
  /** Represents a MOV or MOVZX instruction.
    * @param dest
    *   The destination operand.
    * @param src
    *   The source operand.
    * @param forcedSize
    *   The optional forced size of the instruction.
    */
  case class Mov[T <: Reg[T]](
      dest: Dst[T],
      src: Operand[T],
      override val forcedSize: Option[Size]
  ) extends Instr[T] {
    def instr = if (
      !dest.isInstanceOf[MemoryOperand[T]]
      && dest.getSize > src.getSize
      && !(src.isInstanceOf[Operand.Imm[T]] && src.asInstanceOf[Operand.Imm[T]].value == 0)
    ) "movzx"
    else "mov"
    override def asAsm: String = {
      if (
        dest.isInstanceOf[MemoryOperand[T]] && src
          .isInstanceOf[MemoryOperand[T]]
      ) {
        // Can't have mem->mem
        // throw Exception("Can't have mem->mem")
      }
      s"$instr ${MType.opersAsm(dest, src)}"
    }
    override val dsts = Seq(dest)
    override val srcs = Seq(src)
  }

  /** Represents a conditional move instruction that moves the source operand to
    * the destination if the condition "not equal" (NE) is met.
    *
    * @param dest
    *   The destination register.
    * @param src
    *   The source operand.
    * @tparam T
    *   The type of the register.
    */
  case class CMovNe[T <: Reg[T]](
      dest: Dst[T],
      src: Operand[T]
  ) extends Instr[T] {
    override def asAsm: String = s"cmovne ${MType.opersAsm(dest, src)}"
    override val dsts = Seq(dest)
    override val srcs = Seq(src)
  }

  /** Represents a conditional move instruction (CMOVL) in the assembly
    * language. This instruction moves the value from the source operand to the
    * destination register if the condition is met (less than in this case).
    *
    * @param dest
    *   The destination register where the value will be moved if the condition
    *   is met.
    * @param src
    *   The source operand from which the value will be moved.
    * @tparam T
    *   The type of the register, which must be a subtype of Reg[T].
    */
  case class CMovl[T <: Reg[T]](
      dest: Dst[T],
      src: Operand[T]
  ) extends Instr[T] {
    override def asAsm: String = s"cmovl ${MType.opersAsm(dest, src)}"
    override val dsts = Seq(dest)
    override val srcs = Seq(src)
  }

  /** Represents a conditional move instruction that moves the value from the
    * source operand to the destination if the condition "greater than or equal"
    * (GE) is met.
    *
    * @param dest
    *   The destination register where the value will be moved if the condition
    *   is met.
    * @param src
    *   The source operand from which the value will be moved.
    * @tparam T
    *   A type that extends the Reg trait, representing the type of the
    *   registers.
    */
  case class CMovGe[T <: Reg[T]](
      dest: Dst[T],
      src: Operand[T]
  ) extends Instr[T] {
    override def asAsm: String = s"cmovge ${MType.opersAsm(dest, src)}"
    override val dsts = Seq(dest)
    override val srcs = Seq(src)
  }

  /** Companion object for the `Mov` class, providing an `apply` method for
    * creating instances of `Mov`.
    */
  object Mov {
    def apply[T <: Reg[T]](dest: Dst[T], src: Operand[T]): Mov[T] =
      Mov(dest, src, None)
  }

  /** Represents a PUSH instruction.
    * @param src
    *   The source operand.
    */
  case class Push[T <: Reg[T]](src: Operand[T]) extends Instr[T] {
    override def asAsm: String = s"push ${src.toAsm}"
    override val srcs = Seq(src)
    override val forcedSize = Some(Size.QWORD)
  }

  /** Represents a POP instruction.
    * @param dest
    *   The destination operand.
    */
  case class Pop[T <: Reg[T]](dest: Dst[T]) extends Instr[T] {
    override def asAsm: String = s"pop ${dest.toAsm}"
    override val dsts = Seq(dest)
    override val forcedSize = Some(Size.QWORD)
  }

  /** Represents a LEA instruction.
    * @param dest
    *   The destination register.
    * @param src
    *   The source memory operand.
    */
  case class Lea[T <: Reg[T]](dest: Dst[T], src: MemoryOperand[T])
      extends Instr[T] {
    override def asAsm: String = s"lea ${MType.opersAsm(dest, src)}"
    override val dsts = Seq(dest)
    override val srcs = Seq(src)
  }

  // Arithmetic & Logic
  /** Represents an ADD instruction.
    * @param dest
    *   The destination operand.
    * @param src
    *   The source operand.
    */
  case class Add[T <: Reg[T]](dest: Dst[T], src: Operand[T]) extends Instr[T] {
    override def asAsm: String = s"add ${dest.toAsm}, ${src.toAsm}"
    override val dsts = Seq(dest)
    override val srcs = Seq(src, dest)
  }

  /** Represents a SUB instruction.
    * @param dest
    *   The destination operand.
    * @param src
    *   The source operand.
    */
  case class Sub[T <: Reg[T]](dest: Dst[T], src: Operand[T]) extends Instr[T] {
    override def asAsm: String = s"sub ${dest.toAsm}, ${src.toAsm}"
    override val dsts = Seq(dest)
    override val srcs = Seq(src, dest)
  }

  /** Represents an IMUL instruction.
    * @param src
    *   The source operand.
    * @param optDest
    *   The optional destination operand.
    */
  case class IMul[T <: Reg[T]](src: Operand[T], optDest: Option[Dst[T]] = None)
      extends Instr[T] {

    override def asAsm: String = optDest match {
      case Some(dest) => s"imul ${dest.toAsm}, ${src.toAsm}"
      case None       => s"imul ${src.toAsm}"
    }
    override val dsts = optDest.toSeq
    override val srcs = Seq(src) ++ optDest.toSeq
  }

  /** Represents an IDIV instruction.
    * @param src
    *   The source operand.
    */
  case class IDiv[T <: Reg[T]](src: Operand[T], sizeControl: Dst[T])
      extends Instr[T] {
    override def asAsm: String = src match {
      case x: RealReg => s"idiv ${x.forceSize(sizeControl.getSize).toAsm}"
      case _          => s"idiv ${src.toAsm}"
    }

    override val dsts = Seq(
      GenericReg.Return(Size.QWORD).asInstanceOf[Dst[T]],
      GenericReg.Remainder(Size.QWORD).asInstanceOf[Dst[T]]
    )
    override val srcs =
      Seq(GenericReg.Return(Size.QWORD).asInstanceOf[Dst[T]], src)
  }

  // Bitwise & Shift
  /** Represents an AND instruction.
    * @param dest
    *   The destination operand.
    * @param src
    *   The source operand.
    */
  case class And[T <: Reg[T]](dest: Dst[T], src: Operand[T]) extends Instr[T] {
    override def asAsm: String = s"and ${dest.toAsm}, ${src.toAsm}"
    override val dsts = Seq(dest)
    override val srcs = Seq(src, dest)
  }

  /** Represents an OR instruction.
    * @param dest
    *   The destination operand.
    * @param src
    *   The source operand.
    */
  case class Or[T <: Reg[T]](dest: Dst[T], src: Operand[T]) extends Instr[T] {
    override def asAsm: String = s"or ${dest.toAsm}, ${src.toAsm}"
    override val dsts = Seq(dest)
    override val srcs = Seq(src, dest)
  }

  /** Represents an XOR instruction.
    * @param dest
    *   The destination operand.
    * @param src
    *   The source operand.
    */
  case class Xor[T <: Reg[T]](dest: Dst[T], src: Operand[T]) extends Instr[T] {
    override def asAsm: String = s"xor ${dest.toAsm}, ${src.toAsm}"
    override val dsts = Seq(dest)
    override val srcs = Seq(src, dest)
  }

  /** Represents a NOT instruction.
    * @param dest
    *   The destination operand.
    */
  case class Not[T <: Reg[T]](dest: Dst[T]) extends Instr[T] {
    override def asAsm: String = s"not ${dest.toAsm}"
    override val dsts = Seq(dest)
    override val srcs = Seq(dest)
  }

  /** Represents a NEG instruction.
    * @param dest
    *   The destination operand.
    */
  case class Neg[T <: Reg[T]](dest: Dst[T]) extends Instr[T] {
    override def asAsm: String = s"neg ${dest.toAsm}"
    override val dsts = Seq(dest)
    override val srcs = Seq(dest)
  }

  /** Represents a SHL instruction.
    * @param dest
    *   The destination operand.
    * @param count
    *   The count operand.
    */
  case class Shl[T <: Reg[T]](dest: Dst[T], count: Operand[T])
      extends Instr[T] {
    override def asAsm: String = s"shl ${dest.toAsm}, ${count.toAsm}"
    override val dsts = Seq(dest)
    override val srcs = Seq(count, dest)
  }

  /** Represents a SHR instruction.
    * @param dest
    *   The destination operand.
    * @param count
    *   The count operand.
    */
  case class Shr[T <: Reg[T]](dest: Dst[T], count: Operand[T])
      extends Instr[T] {
    override def asAsm: String = s"shr ${dest.toAsm}, ${count.toAsm}"
    override val dsts = Seq(dest)
    override val srcs = Seq(count, dest)
  }

  // Comparison & Test
  /** Represents a CMP instruction.
    * @param operand1
    *   The first operand.
    * @param operand2
    *   The second operand.
    */
  case class Cmp[T <: Reg[T]](operand1: Operand[T], operand2: Operand[T])
      extends Instr[T] {
    override def asAsm: String = s"cmp ${operand1.toAsm}, ${operand2.toAsm}"
    override val srcs = Seq(operand1, operand2)
  }

  /** Represents a TEST instruction.
    * @param operand1
    *   The first operand.
    * @param operand2
    *   The second operand.
    */
  case class Test[T <: Reg[T]](operand1: Operand[T], operand2: Operand[T])
      extends Instr[T] {
    override def asAsm: String = s"test ${operand1.toAsm}, ${operand2.toAsm}"
    override val srcs = Seq(operand1, operand2)
  }

  /** Abstract class representing a jump instruction in the instruction set.
    *
    * @tparam T
    *   The type of register used in the instruction set.
    * @param label
    *   The label to jump to.
    */
  abstract class Jump[T <: Reg[T]](val label: Label[T]) extends Instr[T] {
    override def asAsm: String = s"${jump} ${label.name}"
    val jump: String
  }

  // Control Flow with Labels
  /** Represents a JMP instruction.
    * @param label
    *   The label to jump to.
    */
  case class Jmp[T <: Reg[T]](l: Label[T]) extends Jump[T](l) {
    override val jump = "jmp"
  }

  /** Represents a JZ instruction.
    * @param label
    *   The label to jump to if zero.
    */
  case class Jz[T <: Reg[T]](l: Label[T]) extends Jump[T](l) {
    override val jump = "jz"
  }

  /** Represents a JNZ instruction.
    * @param label
    *   The label to jump to if not zero.
    */
  case class Jnz[T <: Reg[T]](l: Label[T]) extends Jump[T](l) {
    override val jump = "jnz"
  }

  case class Jo[T <: Reg[T]](l: Label[T]) extends Jump[T](l) {
    override val jump = "jo"
  }

  /** Represents a JG instruction.
    * @param label
    *   The label to jump to if greater than, signed.
    */
  case class Jg[T <: Reg[T]](l: Label[T]) extends Jump[T](l) {
    override val jump = "jg"
  }

  /** Represents a JL instruction.
    * @param label
    *   The label to jump to if less than, signed.
    */
  case class Jl[T <: Reg[T]](l: Label[T]) extends Jump[T](l) {
    override val jump = "jl"
  }

  /** Represents a JA instruction.
    * @param label
    *   The label to jump to if above/greater than, signed.
    */
  case class Ja[T <: Reg[T]](l: Label[T]) extends Jump[T](l) {
    override val jump = "ja"
  }

  /** Represents a JB instruction.
    * @param label
    *   The label to jump to if below/greater than, signed.
    */
  case class Jb[T <: Reg[T]](l: Label[T]) extends Jump[T](l) {
    override val jump = "jb"
  }

  /** Represents a JNE instruction.
    * @param label
    *   The label to jump to if not equal.
    */
  case class Jne[T <: Reg[T]](l: Label[T]) extends Jump[T](l) {
    override val jump = "jne"
  }

  /** Represents a JE instruction.
    * @param label
    *   The label to jump to if equal.
    */
  case class Je[T <: Reg[T]](l: Label[T]) extends Jump[T](l) {
    override val jump = "je"
  }

  /** Represents a jump if greater than or equal to instruction.
    *
    * @param l
    *   the label to jump to if the condition is met
    * @tparam T
    *   the type of the register
    */

  case class Jge[T <: Reg[T]](l: Label[T]) extends Jump[T](l) {
    override val jump = "jge"
  }

  /** Represents a jump if less than or equal to instruction.
    *
    * @param l
    *   the label to jump to if the condition is met
    * @tparam T
    *   the type of the register
    */
  case class Jle[T <: Reg[T]](l: Label[T]) extends Jump[T](l) {
    override val jump = "jle"
  }

  /** Represents a SETE instruction.
    * @param dest
    *   The destination operand.
    */
  case class Sete[T <: Reg[T]](dest: Dst[T]) extends Instr[T] {
    override def asAsm: String = s"sete ${dest.toAsm}"
    override val dsts = Seq(dest)

    override val forcedSize = Some(Size.BYTE)
  }

  /** Represents a SETZ instruction.
    * @param dest
    *   The destination operand.
    */
  case class Setz[T <: Reg[T]](dest: Dst[T]) extends Instr[T] {
    override def asAsm: String = s"setz ${dest.toAsm}"
    override val dsts = Seq(dest)

    override val forcedSize = Some(Size.BYTE)
  }

  /** Represents a conversion instruction in the assembly language.
    *
    * @param dest
    *   The destination register for the conversion.
    * @tparam T
    *   The type of the register, which must be a subtype of `Reg[T]`.
    */
  case class Conv[T <: Reg[T]](dest: Dst[T]) extends Instr[T] {
    override def asAsm: String = dest.getSize match {
      case Size.BYTE  => s"cbw"
      case Size.WORD  => s"cqw"
      case Size.DWORD => s"cwd"
      case Size.QWORD => s"cdq"
    }
  }

  /** Represents a CALL instruction.
    * @param label
    *   The label to call.
    */
  case class Call[T <: Reg[T]](func: Either[String, Label[T]])
      extends Instr[T] {
    override def asAsm: String = func match {
      case Left(f)  => s"call $f"
      case Right(l) => s"call ${l.name}"
    }
    override val dsts = Seq(GenericReg.Return(Size.QWORD).asInstanceOf[Dst[T]])
  }

  /** The `Call` object provides factory methods to create instances of the
    * `Call` class.
    *
    * The `apply` method is overloaded to accept either a function name as a
    * `String` or a `Label`.
    *
    * @example
    *   {{{
    * val callByName = Call("myFunction")
    * val callByLabel = Call(myLabel)
    *   }}}
    */
  object Call {
    def apply[T <: Reg[T]](func: String): Call[T] = Call(Left(func))
    def apply[T <: Reg[T]](label: Label[T]): Call[T] = Call(Right(label))
  }

  /** Represents a RET instruction.
    */
  case class Ret[T <: Reg[T]]() extends Instr[T] {
    override def asAsm: String = "ret\n"
    override val srcs = Seq(
      GenericReg.Return(Size.QWORD).asInstanceOf[Operand[T]]
    )
  }

  /** Represents a COMMENT instruction.
    * @param comment
    *   The comment text.
    */
  case class Comment[T <: Reg[T]](comment: String) extends Instr[T] {
    override def asAsm: String = s"# $comment"
  }

  /** Represents a NEWLINE instruction.
    */
  case class Newline[T <: Reg[T]]() extends Instr[T] {
    override def asAsm: String = ""
  }

  /** Represents a BACKSPACE instruction that removes four spaces.
    */
  case class Backspace[T <: Reg[T]]() extends Instr[T] {
    override def asAsm: String = "\b\b\b\b"
  }

  // System & Misc
  /** Represents a NOP instruction.
    */
  case class Nop[T <: Reg[T]]() extends Instr[T] {
    override def asAsm: String = "nop"
  }

  /** Represents a HLT instruction.
    */
  case class Hlt[T <: Reg[T]]() extends Instr[T] {
    override def asAsm: String = "hlt"
  }
}

sealed trait Directive[T <: Reg[T]] extends Instr[T] {
  override def toAsm: String = asAsm
}

object Directive {

  /** Represents an Intel syntax directive in assembly language.
    *
    * @param additional
    *   Additional options or parameters for the Intel syntax directive.
    */
  case class IntelSyntax[T <: Reg[T]](additional: String) extends Directive[T] {
    override def asAsm: String = s".intel_syntax $additional"
  }

  /** Represents a section directive.
    * @param section
    *   The section name.
    */
  case class Section[T <: Reg[T]](section: String) extends Directive[T] {
    override def asAsm: String = s".section $section"
  }

  /** Represents a global directive.
    * @param symbol
    *   The symbol name.
    */
  case class Global[T <: Reg[T]](symbol: String) extends Directive[T] {
    override def asAsm: String = s".globl $symbol"
  }

  /** Represents an extern directive.
    * @param symbol
    *   The symbol name.
    */
  case class Extern[T <: Reg[T]](symbol: String) extends Directive[T] {
    override def asAsm: String = s".extern $symbol"
  }

  /** Represents an align directive.
    * @param alignment
    *   The alignment value.
    */
  case class Align[T <: Reg[T]](alignment: Int) extends Directive[T] {
    override def asAsm: String = s"  .align $alignment"
  }

  /** Represents a byte directive.
    * @param value
    *   The byte value.
    */
  case class Byte[T <: Reg[T]](value: Int) extends Directive[T] {
    override def asAsm: String = s"  .byte $value"
  }

  /** Represents a int directive.
    * @param value
    *   The int value.
    */
  case class IntDir[T <: Reg[T]](value: Int) extends Directive[T] {
    override def asAsm: String = s"  .int $value"
  }

  /** Represents an ascii directive.
    * @param str
    *   The ASCII string.
    */
  case class Ascii[T <: Reg[T]](str: String) extends Directive[T] {
    override def asAsm: String =
      s"  .ascii \"${str.replace("\"", "\\\"").replace("\n", "\\n").replace("\r", "\\r")}\""
  }

  /** Represents an asciz directive.
    * @param str
    *   The null-terminated ASCII string.
    */
  case class Asciz[T <: Reg[T]](str: String) extends Directive[T] {
    override def asAsm: String =
      s"  .asciz \"${str.replace("\"", "\\\"").replace("\n", "\\n").replace("\r", "\\r")}\""
  }

  /** Represents a `.text` directive in assembly language. This class extends
    * the `Directive` class and overrides the `toAsm` method to return the
    * string representation of the `.text` directive.
    */
  case class Text[T <: Reg[T]]() extends Directive[T] {
    override def asAsm: String = s".text"
  }
}

/** Converts a sequence of `Instr` objects to their assembly language
  * representation and concatenates them into a single string with each
  * instruction on a new line.
  *
  * @param instrs
  *   A sequence of `Instr` objects to be converted to assembly language.
  * @return
  *   A string containing the assembly language representation of the
  *   instructions, with each instruction separated by a newline character.
  */
def prettyPrint(instrs: Seq[Instr[?]]): String =
  instrs.map(_.toAsm).mkString("\n")
