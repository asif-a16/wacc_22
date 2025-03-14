package wacc.backend

import wacc.backend.gen.CodegenCtx
import wacc.backend.Operand._
import wacc.backend.widget.Widget
import wacc.frontend.ast.Ident

/** Represents an assembly instruction.
  * @tparam T
  *   the type of register being used, which must be a subtype of Reg[T]
  */
trait Instr[T <: Reg[T]] extends ASM[T] {
  val dsts: Seq[Dst[T]] = Nil
  val srcs: Seq[Operand[T]] = Nil

  def srcRegs: Seq[T] = srcs.flatMap {
    case r: T @unchecked            => Seq(r)
    case r: MemoryBase[T]           => Seq(r.base.asInstanceOf[T])
    case MType[T](r: MemoryBase[T]) => Seq(r.base.asInstanceOf[T])
    case _                          => Seq()
  } ++ dsts.flatMap {
    case r: MemoryBase[T]           => Seq(r.base.asInstanceOf[T])
    case MType[T](r: MemoryBase[T]) => Seq(r.base.asInstanceOf[T])
    case _                          => Seq()
  }

  def dstRegs: Seq[T] = dsts.collect {
    case r: T @unchecked            => r
    case r: MemoryBase[T]           => r.base.asInstanceOf[T]
    case MType[T](r: MemoryBase[T]) => r.base.asInstanceOf[T]
    case x => throw new Exception("WEE  WOO WEE WOO WEE WOO " + x)
  }

  val forcedSize: Option[Size] = None
}

object Instr {

  /*
   * ╔══════════════════════════════════════╗
   * ║                                      ║
   * ║             Extra Types              ║
   * ║                                      ║
   * ╚══════════════════════════════════════╝
   */

  /** A sealed trait representing instructions that are preserved during Control
    * Flow Analysis (CFA) optimization.
    */
  sealed trait CFAPreservative

  /*
   * ╔══════════════════════════════════════╗
   * ║                                      ║
   * ║                Labels                ║
   * ║                                      ║
   * ╚══════════════════════════════════════╝
   */

  /** Represents a label in assembly code.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param n
    *   The name of the label.
    */
  sealed trait Label[T <: Reg[T]](val n: String)
      extends Instr[T]
      with CFAPreservative

  /** Represents a label for a string with a specific identifier.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param id
    *   The identifier for the string label.
    */
  case class StringLabel[T <: Reg[T]](id: Int) extends Label[T](s".L.str$id")

  /** Represents a label for a function with a specific name.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param name
    *   The name of the function.
    */
  case class FuncLabel[T <: Reg[T]](name: String)
      extends Label[T](s"wacc_$name")

  /** Represents a label for a jump with a specific identifier.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param id
    *   The identifier for the jump label.
    */
  case class JumpLabel[T <: Reg[T]](id: Int) extends Label[T](s".L$id")

  /** Represents a label for the main function in the instruction set.
    *
    * @tparam T
    *   the type of register that extends the Reg trait.
    */
  case class MainLabel[T <: Reg[T]]() extends Label[T]("main")

  /** Represents a label for a builtin function with a specific name.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param name
    *   The name of the builtin function.
    */
  case class BuiltinLabel[T <: Reg[T]](name: String) extends Label[T](s"_$name")

  /** A case class representing a widget label in the instruction set.
    *
    * @param name
    *   the name of the widget label
    * @tparam T
    *   the type of the register, which must be a subtype of Reg[T]
    */
  case class WidgetLabel[T <: Reg[T]](name: String)
      extends Label[T](s".L._$name")

  /** Represents a PLT (Procedure Linkage Table) label in the instruction set.
    *
    * @param name
    *   The name of the label.
    * @tparam T
    *   The type of the register that extends `Reg[T]`.
    */
  case class PltLabel[T <: Reg[T]](name: String) extends Label[T](s"$name@plt")

  /*
   * ╔══════════════════════════════════════╗
   * ║                                      ║
   * ║                Moves                 ║
   * ║                                      ║
   * ╚══════════════════════════════════════╝
   */

  /** Represents a generic move instruction in the instruction set.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param d
    *   the destination operand of the move instruction
    * @param s
    *   the source operand of the move instruction
    */
  sealed class Move[T <: Reg[T]](val d: Dst[T], val s: Operand[T])
      extends Instr[T] {
    override val dsts = Seq(d)
    override val srcs = Seq(s)
  }

  /** Represents a move instruction in the instruction set.
    *
    * @tparam T
    *   the type of the register, which must be a subtype of `Reg[T]`
    * @param dest
    *   The destination register where the value will be moved.
    * @param src
    *   The source operand from which the value will be moved.
    * @param forcedSize
    *   An optional parameter to specify the size of the move operation.
    */
  case class Mov[T <: Reg[T]](
      dest: Dst[T],
      src: Operand[T],
      override val forcedSize: Option[Size] = None
  ) extends Move[T](dest, src)

  /** Represents a conditional move instruction that moves the source operand to
    * the destination if the condition "not equal" (NE) is met.
    *
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination register.
    * @param src
    *   The source operand.
    */
  case class CMovNe[T <: Reg[T]](dest: Dst[T], src: Operand[T])
      extends Move[T](dest, src)

  /** Represents a conditional move instruction (CMOVL) in the assembly
    * language. This instruction moves the value from the source operand to the
    * destination register if the condition is met (less than in this case).
    *
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination register where the value will be moved if the condition
    *   is met.
    * @param src
    *   The source operand from which the value will be moved.
    */
  case class CMovl[T <: Reg[T]](dest: Dst[T], src: Operand[T])
      extends Move[T](dest, src)

  /** Represents a conditional move instruction that moves the value from the
    * source operand to the destination if the condition "greater than or equal"
    * (GE) is met.
    *
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination register where the value will be moved if the condition
    *   is met.
    * @param src
    *   The source operand from which the value will be moved.
    */
  case class CMovGe[T <: Reg[T]](dest: Dst[T], src: Operand[T])
      extends Move[T](dest, src)

  /** Represents a PUSH instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param src
    *   The source operand.
    */
  case class Push[T <: Reg[T]](src: Operand[T]) extends Instr[T] {
    override val srcs = Seq(src)
    override val forcedSize = Some(Size.QWORD)
  }

  /** Represents a POP instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    */
  case class Pop[T <: Reg[T]](dest: Dst[T]) extends Instr[T] {
    override val dsts = Seq(dest)
    override val forcedSize = Some(Size.QWORD)
  }

  /** Represents a LEA instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination register.
    * @param src
    *   The source memory operand.
    */
  case class Lea[T <: Reg[T]](dest: Dst[T], src: MemoryOperand[T])
      extends Move[T](dest, src)

  /*
   * ╔══════════════════════════════════════╗
   * ║                                      ║
   * ║          Arithmetic & Logic          ║
   * ║                                      ║
   * ╚══════════════════════════════════════╝
   */

  /** Represents a binary operation instruction in the instruction set.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param d
    *   The destination register where the result of the binary operation will
    *   be stored.
    * @param s
    *   The source operand for the binary operation.
    */
  sealed class BinOp[T <: Reg[T]](val d: Dst[T], val s: Operand[T])
      extends Instr[T] {
    override val dsts = Seq(d)
    override val srcs = Seq(s, d)
  }

  /** Represents a unary operation instruction in the instruction set.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param d
    *   The destination register for the unary operation.
    */
  sealed class UnOp[T <: Reg[T]](val d: Dst[T]) extends Instr[T] {
    override val dsts = Seq(d)
    override val srcs = Seq(d)
  }

  /** Represents an ADD instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    * @param src
    *   The source operand.
    */
  case class Add[T <: Reg[T]](
      dest: Dst[T],
      src: Operand[T],
      override val forcedSize: Option[Size] = None
  ) extends BinOp[T](dest, src)

  /** Represents a SUB instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    * @param src
    *   The source operand.
    */
  case class Sub[T <: Reg[T]](dest: Dst[T], src: Operand[T])
      extends BinOp[T](dest, src)

  /** Represents an IMUL instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param src
    *   The source operand.
    * @param dest
    *   The destination destination operand.
    */
  case class IMul[T <: Reg[T]](
      dest: Dst[T],
      src: Operand[T],
      override val forcedSize: Option[Size] = None
  ) extends BinOp[T](dest, src)

  /** Represents an AND instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    * @param src
    *   The source operand.
    */
  case class And[T <: Reg[T]](dest: Dst[T], src: Operand[T])
      extends BinOp[T](dest, src)

  /** Represents an INC instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    */
  case class Inc[T <: Reg[T]](dest: Dst[T]) extends UnOp[T](dest)

  /** Represents a DEC instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    */
  case class Dec[T <: Reg[T]](dest: Dst[T]) extends UnOp[T](dest)

  /** Represents an OR instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    * @param src
    *   The source operand.
    */
  case class Or[T <: Reg[T]](dest: Dst[T], src: Operand[T])
      extends BinOp[T](dest, src)

  /** Represents an XOR instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    * @param src
    *   The source operand.
    */
  case class Xor[T <: Reg[T]](dest: Dst[T], src: Operand[T])
      extends BinOp[T](dest, src)

  /** Represents a SHL instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    * @param count
    *   The count operand.
    */
  case class Shl[T <: Reg[T]](dest: Dst[T], count: Operand[T])
      extends BinOp[T](dest, count)

  /** Represents a SHR instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    * @param count
    *   The count operand.
    */
  case class Shr[T <: Reg[T]](dest: Dst[T], count: Operand[T])
      extends BinOp[T](dest, count)

  /** Represents an IDIV instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param src
    *   The source operand.
    */
  case class IDiv[T <: Reg[T]](src: Operand[T], sizeControl: Dst[T])
      extends Instr[T] {
    override val dsts = Seq(
      GenericReg.Return(Size.QWORD).asInstanceOf[Dst[T]],
      GenericReg.Remainder(Size.QWORD).asInstanceOf[Dst[T]]
    )
    override val srcs =
      Seq(GenericReg.Return(Size.QWORD).asInstanceOf[Dst[T]], src)
  }

  /** Represents a NOT instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    */
  case class Not[T <: Reg[T]](dest: Dst[T]) extends UnOp[T](dest)

  /** Represents a NEG instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    */
  case class Neg[T <: Reg[T]](dest: Dst[T]) extends UnOp[T](dest)

  /*
   * ╔══════════════════════════════════════╗
   * ║                                      ║
   * ║          Comparison & Test           ║
   * ║                                      ║
   * ╚══════════════════════════════════════╝
   */

  /** Represents a comparison instruction in the instruction set.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param fst
    *   the first operand to be compared
    * @param snd
    *   the second operand to be compared
    * @constructor
    *   Creates a new Compare instruction with the specified operands.
    * @extends
    *   Instr[T] the base class for all instructions
    */
  sealed class Compare[T <: Reg[T]](val fst: Operand[T], val snd: Operand[T])
      extends Instr[T] {
    override val srcs = Seq(fst, snd)
  }

  /** Represents a CMP instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param o1
    *   The first operand.
    * @param o2
    *   The second operand.
    */
  case class Cmp[T <: Reg[T]](o1: Operand[T], o2: Operand[T])
      extends Compare[T](o1, o2)

  /** Represents a TEST instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param o1
    *   The first operand.
    * @param o2
    *   The second operand.
    */
  case class Test[T <: Reg[T]](o1: Operand[T], o2: Operand[T])
      extends Compare[T](o1, o2)

  /*
   * ╔══════════════════════════════════════╗
   * ║                                      ║
   * ║                Jumps                 ║
   * ║                                      ║
   * ╚══════════════════════════════════════╝
   */

  /** Abstract class representing a jump instruction in the instruction set.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param label
    *   The label to jump to
    * @param jump
    *   The jump instruction
    */
  abstract class Jump[T <: Reg[T]](val label: Label[T], val jump: String)
      extends Instr[T]
      with CFAPreservative {
    val sideEffect: Boolean = false
  }

  /** Represents a JMP instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param label
    *   The label to jump to.
    */
  case class Jmp[T <: Reg[T]](l: Label[T]) extends Jump[T](l, "jmp")

  /** Object Jmp provides a method to create a new Jmp instance.
    */
  object Jmp {

    /** Creates a new Jmp instance with a given widget.
      *
      * @param w
      *   the widget to be added to the context
      * @param ctx
      *   the code generation context
      * @tparam T
      *   the type of the register
      * @return
      *   a new Jmp instance
      */
    def apply[T <: Reg[T]](w: Widget)(using ctx: CodegenCtx): Jmp[T] =
      new Jmp[T](BuiltinLabel(ctx.addWidget(w))) {
        override val sideEffect: Boolean = w.getSideEffects()
      }
  }

  /** Represents a JZ instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param label
    *   The label to jump to if zero.
    */
  case class Jz[T <: Reg[T]](l: Label[T]) extends Jump[T](l, "jz")

  /** Object Jz provides a method to create a new Jmp instance.
    */
  object Jz {

    /** Creates a new Jz instance with a given widget.
      *
      * @param w
      *   the widget to be added to the context
      * @param ctx
      *   the code generation context
      * @tparam T
      *   the type of the register
      * @return
      *   a new Jz instance
      */
    def apply[T <: Reg[T]](w: Widget)(using ctx: CodegenCtx): Jz[T] =
      new Jz[T](BuiltinLabel(ctx.addWidget(w))) {
        override val sideEffect: Boolean = w.getSideEffects()
      }
  }

  /** Represents a JNZ instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param label
    *   The label to jump to if not zero.
    */
  case class Jnz[T <: Reg[T]](l: Label[T]) extends Jump[T](l, "jnz")

  /** Object Jnz provides a method to create a new Jnz instance.
    */
  object Jnz {

    /** Creates a new Jnz instance with a given widget.
      *
      * @param w
      *   the widget to be added to the context
      * @param ctx
      *   the code generation context
      * @tparam T
      *   the type of the register
      * @return
      *   a new Jnz instance
      */
    def apply[T <: Reg[T]](w: Widget)(using ctx: CodegenCtx): Jnz[T] =
      new Jnz[T](BuiltinLabel(ctx.addWidget(w))) {
        override val sideEffect: Boolean = w.getSideEffects()
      }
  }

  /** Represents a JO (Jump if Overflow) instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param l
    *   The label to jump to if an overflow occurs.
    */
  case class Jo[T <: Reg[T]](l: Label[T]) extends Jump[T](l, "jo")

  /** Object Jo provides a method to create a new Jo instance.
    */
  object Jo {

    /** Creates a new Jo instance with a given widget.
      *
      * @param w
      *   the widget to be added to the context
      * @param ctx
      *   the code generation context
      * @tparam T
      *   the type of the register
      * @return
      *   a new Jo instance
      */
    def apply[T <: Reg[T]](w: Widget)(using ctx: CodegenCtx): Jo[T] =
      new Jo[T](BuiltinLabel(ctx.addWidget(w))) {
        override val sideEffect: Boolean = w.getSideEffects()
      }
  }

  /** Represents a JG instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param label
    *   The label to jump to if greater than, signed.
    */
  case class Jg[T <: Reg[T]](l: Label[T]) extends Jump[T](l, "jg")

  /** Object Jg provides a method to create a new Jg instance.
    */
  object Jg {

    /** Creates a new Jg instance with a given widget.
      *
      * @param w
      *   the widget to be added to the context
      * @param ctx
      *   the code generation context
      * @tparam T
      *   the type of the register
      * @return
      *   a new Jg instance
      */
    def apply[T <: Reg[T]](w: Widget)(using ctx: CodegenCtx): Jg[T] =
      new Jg[T](BuiltinLabel(ctx.addWidget(w))) {
        override val sideEffect: Boolean = w.getSideEffects()
      }
  }

  /** Represents a JL instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param label
    *   The label to jump to if less than, signed.
    */
  case class Jl[T <: Reg[T]](l: Label[T]) extends Jump[T](l, "jl")

  /** Object Jl provides a method to create a new Jl instance.
    */
  object Jl {

    /** Creates a new Jl instance with a given widget.
      *
      * @param w
      *   the widget to be added to the context
      * @param ctx
      *   the code generation context
      * @tparam T
      *   the type of the register
      * @return
      *   a new Jl instance
      */
    def apply[T <: Reg[T]](w: Widget)(using ctx: CodegenCtx): Jl[T] =
      new Jl[T](BuiltinLabel(ctx.addWidget(w))) {
        override val sideEffect: Boolean = w.getSideEffects()
      }
  }

  /** Represents a JA instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param label
    *   The label to jump to if above/greater than, signed.
    */
  case class Ja[T <: Reg[T]](l: Label[T]) extends Jump[T](l, "ja")

  /** Object Ja provides a method to create a new Ja instance.
    */
  object Ja {

    /** Creates a new Ja instance with a given widget.
      *
      * @param w
      *   the widget to be added to the context
      * @param ctx
      *   the code generation context
      * @tparam T
      *   the type of the register
      * @return
      *   a new Ja instance
      */
    def apply[T <: Reg[T]](w: Widget)(using ctx: CodegenCtx): Ja[T] =
      new Ja[T](BuiltinLabel(ctx.addWidget(w))) {
        override val sideEffect: Boolean = w.getSideEffects()
      }
  }

  /** Represents a JB instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param label
    *   The label to jump to if below/greater than, signed.
    */
  case class Jb[T <: Reg[T]](l: Label[T]) extends Jump[T](l, "jb")

  /** Object Jb provides a method to create a new Jb instance.
    */
  object Jb {

    /** Creates a new Jb instance with a given widget.
      *
      * @param w
      *   the widget to be added to the context
      * @param ctx
      *   the code generation context
      * @tparam T
      *   the type of the register
      * @return
      *   a new Jb instance
      */
    def apply[T <: Reg[T]](w: Widget)(using ctx: CodegenCtx): Jb[T] =
      new Jb[T](BuiltinLabel(ctx.addWidget(w))) {
        override val sideEffect: Boolean = w.getSideEffects()
      }
  }

  /** Represents a JNE instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param label
    *   The label to jump to if not equal.
    */
  case class Jne[T <: Reg[T]](l: Label[T]) extends Jump[T](l, "jne")

  /** Object Jne provides a method to create a new Jne instance.
    */
  object Jne {

    /** Creates a new Jne instance with a given widget.
      *
      * @param w
      *   the widget to be added to the context
      * @param ctx
      *   the code generation context
      * @tparam T
      *   the type of the register
      * @return
      *   a new Jne instance
      */
    def apply[T <: Reg[T]](w: Widget)(using ctx: CodegenCtx): Jne[T] =
      new Jne[T](BuiltinLabel(ctx.addWidget(w))) {
        override val sideEffect: Boolean = w.getSideEffects()
      }
  }

  /** Represents a JE instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param label
    *   The label to jump to if equal.
    */
  case class Je[T <: Reg[T]](l: Label[T]) extends Jump[T](l, "je")

  /** Object Je provides a method to create a new Je instance.
    */
  object Je {

    /** Creates a new Je instance with a given widget.
      *
      * @param w
      *   the widget to be added to the context
      * @param ctx
      *   the code generation context
      * @tparam T
      *   the type of the register
      * @return
      *   a new Je instance
      */
    def apply[T <: Reg[T]](w: Widget)(using ctx: CodegenCtx): Je[T] =
      new Je[T](BuiltinLabel(ctx.addWidget(w))) {
        override val sideEffect: Boolean = w.getSideEffects()
      }
  }

  /** Represents a jump if greater than or equal to instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param l
    *   the label to jump to if the condition is met
    */
  case class Jge[T <: Reg[T]](l: Label[T]) extends Jump[T](l, "jge")

  /** Object Jge provides a method to create a new Jge instance.
    */
  object Jge {

    /** Creates a new Jge instance with a given widget.
      *
      * @param w
      *   the widget to be added to the context
      * @param ctx
      *   the code generation context
      * @tparam T
      *   the type of the register
      * @return
      *   a new Jge instance
      */
    def apply[T <: Reg[T]](w: Widget)(using ctx: CodegenCtx): Jge[T] =
      new Jge[T](BuiltinLabel(ctx.addWidget(w))) {
        override val sideEffect: Boolean = w.getSideEffects()
      }
  }

  /** Represents a jump if less than or equal to instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param l
    *   the label to jump to if the condition is met
    */
  case class Jle[T <: Reg[T]](l: Label[T]) extends Jump[T](l, "jle")

  /** Object Jle provides a method to create a new Jle instance.
    */
  object Jle {

    /** Creates a new Jle instance with a given widget.
      *
      * @param w
      *   the widget to be added to the context
      * @param ctx
      *   the code generation context
      * @tparam T
      *   the type of the register
      * @return
      *   a new Jle instance
      */
    def apply[T <: Reg[T]](w: Widget)(using ctx: CodegenCtx): Jle[T] =
      new Jle[T](BuiltinLabel(ctx.addWidget(w))) {
        override val sideEffect: Boolean = w.getSideEffects()
      }
  }

  /*
   * ╔══════════════════════════════════════╗
   * ║                                      ║
   * ║                Flags                 ║
   * ║                                      ║
   * ╚══════════════════════════════════════╝
   */

  /** Represents a flag instruction in the instruction set.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param d
    *   The destination register for the flag instruction.
    */
  sealed class Flag[T <: Reg[T]](val d: Dst[T]) extends Instr[T] {
    override val dsts = Seq(d)
    override val forcedSize: Option[Size] = Some(Size.BYTE)
  }

  /** Represents a SETE instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    */
  case class Sete[T <: Reg[T]](dest: Dst[T]) extends Flag[T](dest)

  /** Represents a SETNE instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    */
  case class Setne[T <: Reg[T]](dest: Dst[T]) extends Flag[T](dest)

  /** Represents a SETG instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    */
  case class Setg[T <: Reg[T]](dest: Dst[T]) extends Flag[T](dest)

  /** Represents a SETL instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    */
  case class Setl[T <: Reg[T]](dest: Dst[T]) extends Flag[T](dest)

  /** Represents a SETGE instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    */
  case class Setge[T <: Reg[T]](dest: Dst[T]) extends Flag[T](dest)

  /** Represents a SETLE instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    */
  case class Setle[T <: Reg[T]](dest: Dst[T]) extends Flag[T](dest)
  
  /** Represents a SETZ instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination operand.
    */
  case class Setz[T <: Reg[T]](dest: Dst[T]) extends Flag[T](dest)

  /*
   * ╔══════════════════════════════════════╗
   * ║                                      ║
   * ║              Conversion              ║
   * ║                                      ║
   * ╚══════════════════════════════════════╝
   */

  /** Represents a conversion instruction in the assembly language.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param dest
    *   The destination register for the conversion.
    */
  case class Conv[T <: Reg[T]](dest: Dst[T]) extends Instr[T]

  /*
   * ╔══════════════════════════════════════╗
   * ║                                      ║
   * ║              Functions               ║
   * ║                                      ║
   * ╚══════════════════════════════════════╝
   */

  /** Represents a CALL instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param func
    *   a label representing the function to call
    */
  case class Call[T <: Reg[T]](func: Label[T], val IO: Boolean = false)
      extends Instr[T]
      with CFAPreservative {
    override val dsts = Seq(GenericReg.Return(Size.QWORD).asInstanceOf[Dst[T]])
  }

  /** Companion object for the `Call` class.
    */
  object Call {

    /** Creates a new instance of `Call` with a given widget.
      *
      * @param w
      *   The widget to be added.
      * @param ctx
      *   The implicit `CodegenCtx` context.
      * @tparam T
      *   The type of the register, which must be a subtype of `Reg[T]`.
      * @return
      *   A new instance of `Call[T]` with the widget added to the context.
      */
    def apply[T <: Reg[T]](w: Widget)(using ctx: CodegenCtx): Call[T] =
      new Call[T](BuiltinLabel(ctx.addWidget(w)), w.getSideEffects())

    /** Creates a new `Call` instruction with the given function name.
      *
      * @param name
      *   The identifier of the function to call.
      * @tparam T
      *   The type of the register.
      * @return
      *   A new `Call` instruction with the specified function label.
      */
    def apply[T <: Reg[T]](name: Ident): Call[T] =
      new Call[T](FuncLabel(name.ident))
  }

  /** Represents a RET instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    */
  case class Ret[T <: Reg[T]]() extends Instr[T] {
    override val srcs = Seq(
      GenericReg.Return(Size.QWORD).asInstanceOf[Operand[T]]
    )
  }

  /*
   * ╔══════════════════════════════════════╗
   * ║                                      ║
   * ║               Comments               ║
   * ║                                      ║
   * ╚══════════════════════════════════════╝
   */

  /** Represents a COMMENT instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    * @param comment
    *   The comment text.
    */
  case class Comment[T <: Reg[T]](comment: String) extends Instr[T]

  /*
   * ╔══════════════════════════════════════╗
   * ║                                      ║
   * ║               Newline                ║
   * ║                                      ║
   * ╚══════════════════════════════════════╝
   */

  /** Represents a NEWLINE instruction.
    * @tparam T
    *   the type of register being used, which must be a subtype of Reg[T]
    */
  case class Newline[T <: Reg[T]]() extends Instr[T]
}
