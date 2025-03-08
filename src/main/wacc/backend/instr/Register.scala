package wacc.backend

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
}

/** The `GenericReg` object contains various case classes and objects that
  * represent different types of generic registers. These registers are used in
  * assembly language programming and are mapped to specific real registers with
  * different sizes.
  */
object GenericReg {
  import RealReg._
  import Size._

  val callerSavedGeneric: Seq[GenericReg] = Seq(
    DestinationIndex(),
    SourcePointer(),
    Remainder(),
    Count(),
    Temp8(),
    Temp9()
  )
  val calleeSavedGeneric: Seq[GenericReg] =
    Seq(BasePointer(), Base(), Temp12(), Temp13(), Temp14(), Temp15())

  /** Represents a generic register with a given identifier.
    * @param id
    *   The identifier of the generic register.
    */
  case class Generic(val id: Int, s: Size = QWORD) extends GenericReg(s) {
    override def forceSize(size: Size): Generic = Generic(id, size)
  }

  /** Represents the `rax` return register with a specified size.
    * @param size
    *   The size of the register, default is `QWORD`.
    */
  case class Return(override val size: Size = QWORD)
      extends MappedGenericReg(size, RAX(_))

  /** Represents the `rbp` base pointer register with a specified size.
    * @param size
    *   The size of the register, default is `QWORD`.
    */
  case class BasePointer(override val size: Size = QWORD)
      extends MappedGenericReg(size, RBP(_))

  /** Represents the `rcx` register with a specified size.
    * @param size
    *   The size of the register, default is `QWORD`.
    */
  case class Counter(override val size: Size = QWORD)
      extends MappedGenericReg(size, RCX(_))

  /** Represents the `rdx` register used in division operations with a specified
    * size.
    * @param size
    *   The size of the register, default is `QWORD`.
    */
  case class Remainder(override val size: Size = QWORD)
      extends MappedGenericReg(size, RDX(_))

  /** Represents the `rsp` stack pointer register with a specified size.
    * @param size
    *   The size of the register, default is `QWORD`.
    */
  case class StackPointer(override val size: Size = QWORD)
      extends MappedGenericReg(size, RSP(_))

  case class Count(override val size: Size = QWORD)
      extends MappedGenericReg(size, RCX(_))

  case class Base(override val size: Size = QWORD)
      extends MappedGenericReg(size, RBX(_))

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

  /** Represents the `rsi` source index register with a specified size.
    * @param size
    *   The size of the register, default is `QWORD`.
    */
  case class SourcePointer(override val size: Size = QWORD)
      extends MappedGenericReg(size, RSI(_))

  /** Represents a temporary register Temp8 with a specified size.
    *
    * @param size
    *   The size of the register, default is QWORD.
    */
  case class Temp8(override val size: Size = QWORD)
      extends MappedGenericReg(size, R8(_))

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

  /** Represents a temporary register Temp11 with a specified size.
    *
    * @param size
    *   The size of the register, default is QWORD.
    */
  case class Temp11(override val size: Size = QWORD)
      extends MappedGenericReg(size, R11(_))

  /** Represents a temporary register Temp12 with a specified size.
    *
    * @param size
    *   The size of the register, default is QWORD.
    */
  case class Temp12(override val size: Size = QWORD)
      extends MappedGenericReg(size, R12(_))

  /** Represents a temporary register Temp13 with a specified size.
    *
    * @param size
    *   The size of the register, default is QWORD.
    */
  case class Temp13(override val size: Size = QWORD)
      extends MappedGenericReg(size, R13(_))

  /** Represents a temporary register Temp14 with a specified size.
    *
    * @param size
    *   The size of the register, default is QWORD.
    */
  case class Temp14(override val size: Size = QWORD)
      extends MappedGenericReg(size, R14(_))

  /** Represents a temporary register Temp15 with a specified size.
    *
    * @param size
    *   The size of the register, default is QWORD.
    */
  case class Temp15(override val size: Size = QWORD)
      extends MappedGenericReg(size, R15(_))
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
    *   - "qword" for 64-bit ()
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
  def getAsm: String = regs(size.ordinal)
  override def forceSize(s: Size = Size.QWORD): RealReg = RealReg(s, regs*)
  override def getSize = size
}

object RealReg {

  /** A sequence of available real registers for allocation.
    */
  val available = Seq(
    R15(),
    R14(),
    R13(),
    R12(),
    R11(),
    R10(),
    R9(),
    R8(),
    RDI(),
    RSI(),
    RCX(),
    RBX()
  )

  val callerSaved = Seq(RCX(), RSI(), RDI(), R8(), R9(), R10(), R11())
  val calleeSaved = Seq(RBP(), RBX(), R12(), R13(), R14(), R15())

  /** Represents the base pointer register (RBP).
    *
    * @param s
    *   The size of the register.
    */
  case class RBP(s: Size = Size.QWORD)
      extends RealReg(s, "rbp", "ebp", "bp", "bpl")

  /** Represents the stack pointer register (RSP).
    *
    * @param s
    *   The size of the register.
    */
  case class RSP(s: Size = Size.QWORD)
      extends RealReg(s, "rsp", "esp", "sp", "spl")

  /** Represents the source index register (RSI).
    *
    * @param s
    *   The size of the register.
    */
  case class RSI(s: Size = Size.QWORD)
      extends RealReg(s, "rsi", "esi", "si", "sil")

  /** Represents the destination index register (RDI).
    *
    * @param s
    *   The size of the register.
    */
  case class RDI(s: Size = Size.QWORD)
      extends RealReg(s, "rdi", "edi", "di", "dil")

  /** Represents the instruction pointer register (RIP).
    *
    * @param s
    *   The size of the register.
    */
  case class RIP(s: Size = Size.QWORD)
      extends RealReg(s, "rip", "eip", "ip", "ipl")

  /** Represents the data register (RDX).
    *
    * @param s
    *   The size of the register.
    */
  case class RDX(s: Size = Size.QWORD)
      extends RealReg(s, "rdx", "edx", "dx", "dl")

  /** Represents the accumulator register (RAX).
    *
    * @param s
    *   The size of the register.
    */
  case class RAX(s: Size = Size.QWORD)
      extends RealReg(s, "rax", "eax", "ax", "al")

  /** Represents the base register (RBX).
    *
    * @param s
    *   The size of the register.
    */
  case class RBX(s: Size = Size.QWORD)
      extends RealReg(s, "rbx", "ebx", "bx", "bl")

  /** Represents the count register (RCX).
    *
    * @param s
    *   The size of the register.
    */
  case class RCX(s: Size = Size.QWORD)
      extends RealReg(s, "rcx", "ecx", "cx", "cl")

  /** Represents the R8 register in the x86-64 architecture.
    *
    * @param s
    *   The size of the register.
    */
  case class R8(s: Size = Size.QWORD)
      extends RealReg(s, "r8", "r8d", "r8w", "r8b")

  /** Represents the R9 register in the x86-64 architecture.
    *
    * @param s
    *   The size of the register.
    */
  case class R9(s: Size = Size.QWORD)
      extends RealReg(s, "r9", "r9d", "r9w", "r9b")

  /** Represents the R10 register in the x86-64 architecture.
    *
    * @param s
    *   The size of the register.
    */
  case class R10(s: Size = Size.QWORD)
      extends RealReg(s, "r10", "r10d", "r10w", "r10b")

  /** Represents the R11 register in the x86-64 architecture.
    *
    * @param s
    *   The size of the register.
    */
  case class R11(s: Size = Size.QWORD)
      extends RealReg(s, "r11", "r11d", "r11w", "r11b")

  /** Represents the R12 register in the x86-64 architecture.
    *
    * @param s
    *   The size of the register.
    */
  case class R12(s: Size = Size.QWORD)
      extends RealReg(s, "r12", "r12d", "r12w", "r12b")

  /** Represents the R13 register in the x86-64 architecture.
    *
    * @param s
    *   The size of the register.
    */
  case class R13(s: Size = Size.QWORD)
      extends RealReg(s, "r13", "r13d", "r13w", "r13b")

  /** Represents the R14 register in the x86-64 architecture.
    *
    * @param s
    *   The size of the register.
    */
  case class R14(s: Size = Size.QWORD)
      extends RealReg(s, "r14", "r14d", "r14w", "r14b")

  /** Represents the R15 register in the x86-64 architecture.
    *
    * @param s
    *   The size of the register.
    */
  case class R15(s: Size = Size.QWORD)
      extends RealReg(s, "r15", "r15d", "r15w", "r15b")

  /** Represents the location of the stack in x86-64 architecture.
    *
    * @param n
    *   The index of the elem on the stack.
    */
  case class SpillReg(n: Int, s: Size = Size.QWORD)
      extends RealReg(s, s"spill${n}") {
    override def getAsm: String = s"[rsp + ${n * s.size}]"
  }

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

  /** Retrieves the type of the given register.
    *
    * @param reg1
    *   The register from which to get the type.
    * @return
    *   The type of the first register in the list of registers.
    */
  def getType(reg1: RealReg): String = reg1.regs.head
}
