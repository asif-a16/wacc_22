package wacc.backend

/** Represents an assembly language instruction or operand.
  */
sealed trait ASM {
  def toAsm: String
}

/** Represents an operand in an assembly instruction.
  */
sealed trait Operand extends ASM

/** Represents a memory operand in an assembly instruction.
  */
sealed trait MemoryOperand extends Operand

object Operand {

  /** Represents a register operand.
    * @param name
    *   The name of the register.
    */
  case class Register(name: String) extends Operand {
    override def toAsm: String = name
  }

  val RBP = Register("rbp")
  val RSP = Register("rsp")

  val RSI = Register("rsi")
  val ESI = Register("esi")

  val RDI = Register("rdi")
  val EDI = Register("edi")

  val RIP = Register("rip")

  val RDX = Register("rdx")

  val RAX = Register("rax")
  val EAX = Register("eax")
  val AX = Register("ax")

  val DIL = Register("dil")
  val AL = Register("al")

  /** Represents an immediate value operand.
    * @param value
    *   The immediate value.
    */
  case class Imm(value: Int) extends Operand {
    override def toAsm: String = s"$${value}" // Intel-style immediate
  }

  /**
   * Represents a memory type with a specific type string and an inner memory operand.
   *
   * @param t the type string representing the memory type
   * @param inner the inner memory operand
   */
  case class MType(t: String, inner: MemoryOperand) extends MemoryOperand {
    def toAsm: String = s"$t ${inner.toAsm}"
  }

  /** Represents a memory address operand.
    * @param address
    *   The memory address.
    */
  case class Memory(address: Int) extends MemoryOperand {
    override def toAsm: String = s"[0x${address.toHexString}]"
  }

  /** Represents a memory address operand with a label.
    * @param label
    *   The label.
    */
  case class MemoryLabel(label: Instr.Label) extends MemoryOperand {
    override def toAsm: String = s"[${label.toString}]"
  }

  // Memory Addressing Modes
  /** Represents a memory operand with a base register and optional offset.
    * @param base
    *   The base register.
    * @param offset
    *   The optional offset.
    */
  case class MemoryBase(
      base: Register,
      offset: Option[Either[Imm, Instr.Label]]
  ) extends MemoryOperand {

    override def toAsm: String = offset match {
      case Some(Left(o))  => s"[${base.toAsm} + ${o.toAsm}]"
      case Some(Right(l)) => s"[${base.toAsm} + ${l.toAsm}]"
      case None           => s"[${base.toAsm}]"
    }
  }

  /** The `MemoryBase` object provides factory methods to create instances of
    * `MemoryBase`.
    */
  object MemoryBase {

    /**
     * Creates a MemoryBase instance with the given base register and no offset.
     *
     * @param base the base register to be used for the MemoryBase
     * @return a MemoryBase instance with the specified base register and no offset
     */
    def apply(base: Register): MemoryBase = MemoryBase(base, None)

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
    def apply(base: Register, offset: Imm): MemoryBase =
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
    def apply(base: Register, offset: Instr.Label): MemoryBase =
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
  case class MemoryBaseIndex(
      base: Register,
      index: Register,
      scale: Imm = Imm(1),
      offset: Option[Either[Imm, Instr.Label]] = None
  ) extends MemoryOperand {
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
sealed trait Instr extends ASM

object Instr {

  /** Represents a label in assembly code.
    * @param name
    *   The name of the label.
    */
  case class Label(name: String) extends Instr {
    override def toAsm: String = s"$name:"
  }

  // Data Movement
  /** Represents a MOV instruction.
    * @param dest
    *   The destination operand.
    * @param src
    *   The source operand.
    */
  case class Mov(dest: Operand, src: Operand) extends Instr {
    def toAsm: String = s"mov ${dest.toAsm}, ${src.toAsm}"
  }

  /** Represents a PUSH instruction.
    * @param src
    *   The source operand.
    */
  case class Push(src: Operand) extends Instr {
    def toAsm: String = s"push ${src.toAsm}"
  }

  /** Represents a POP instruction.
    * @param dest
    *   The destination operand.
    */
  case class Pop(dest: Operand) extends Instr {
    def toAsm: String = s"pop ${dest.toAsm}"
  }

  /** Represents a LEA instruction.
    * @param dest
    *   The destination register.
    * @param src
    *   The source memory operand.
    */
  case class Lea(dest: Operand.Register, src: MemoryOperand) extends Instr {
    def toAsm: String = s"lea ${dest.toAsm}, ${src.toAsm}"
  }

  // Arithmetic & Logic
  /** Represents an ADD instruction.
    * @param dest
    *   The destination operand.
    * @param src
    *   The source operand.
    */
  case class Add(dest: Operand, src: Operand) extends Instr {
    def toAsm: String = s"add ${dest.toAsm}, ${src.toAsm}"
  }

  /** Represents a SUB instruction.
    * @param dest
    *   The destination operand.
    * @param src
    *   The source operand.
    */
  case class Sub(dest: Operand, src: Operand) extends Instr {
    def toAsm: String = s"sub ${dest.toAsm}, ${src.toAsm}"
  }

  /** Represents a MUL instruction.
    * @param src
    *   The source operand.
    */
  case class Mul(src: Operand) extends Instr {
    def toAsm: String = s"mul ${src.toAsm}"
  }

  /** Represents an IMUL instruction.
    * @param src
    *   The source operand.
    * @param optDest
    *   The optional destination operand.
    */
  case class IMul(src: Operand, optDest: Option[Operand] = None) extends Instr {
    def toAsm: String = optDest match {
      case Some(dest) => s"imul ${dest.toAsm}, ${src.toAsm}"
      case None       => s"imul ${src.toAsm}"
    }
  }

  /** Represents a DIV instruction.
    * @param src
    *   The source operand.
    */
  case class Div(src: Operand) extends Instr {
    def toAsm: String = s"div ${src.toAsm}"
  }

  /** Represents an IDIV instruction.
    * @param src
    *   The source operand.
    */
  case class IDiv(src: Operand) extends Instr {
    def toAsm: String = s"idiv ${src.toAsm}"
  }

  /** Represents an INC instruction.
    * @param dest
    *   The destination operand.
    */
  case class Inc(dest: Operand) extends Instr {
    def toAsm: String = s"inc ${dest.toAsm}"
  }

  /** Represents a DEC instruction.
    * @param dest
    *   The destination operand.
    */
  case class Dec(dest: Operand) extends Instr {
    def toAsm: String = s"dec ${dest.toAsm}"
  }

  // Bitwise & Shift
  /** Represents an AND instruction.
    * @param dest
    *   The destination operand.
    * @param src
    *   The source operand.
    */
  case class And(dest: Operand, src: Operand) extends Instr {
    def toAsm: String = s"and ${dest.toAsm}, ${src.toAsm}"
  }

  /** Represents an OR instruction.
    * @param dest
    *   The destination operand.
    * @param src
    *   The source operand.
    */
  case class Or(dest: Operand, src: Operand) extends Instr {
    def toAsm: String = s"or ${dest.toAsm}, ${src.toAsm}"
  }

  /** Represents an XOR instruction.
    * @param dest
    *   The destination operand.
    * @param src
    *   The source operand.
    */
  case class Xor(dest: Operand, src: Operand) extends Instr {
    def toAsm: String = s"xor ${dest.toAsm}, ${src.toAsm}"
  }

  /** Represents a NOT instruction.
    * @param dest
    *   The destination operand.
    */
  case class Not(dest: Operand) extends Instr {
    def toAsm: String = s"not ${dest.toAsm}"
  }

  /** Represents a NEG instruction.
    * @param dest
    *   The destination operand.
    */
  case class Neg(dest: Operand) extends Instr {
    def toAsm: String = s"neg ${dest.toAsm}"
  }

  /** Represents a SHL instruction.
    * @param dest
    *   The destination operand.
    * @param count
    *   The count operand.
    */
  case class Shl(dest: Operand, count: Operand) extends Instr {
    def toAsm: String = s"shl ${dest.toAsm}, ${count.toAsm}"
  }

  /** Represents a SHR instruction.
    * @param dest
    *   The destination operand.
    * @param count
    *   The count operand.
    */
  case class Shr(dest: Operand, count: Operand) extends Instr {
    def toAsm: String = s"shr ${dest.toAsm}, ${count.toAsm}"
  }

  // Comparison & Test
  /** Represents a CMP instruction.
    * @param operand1
    *   The first operand.
    * @param operand2
    *   The second operand.
    */
  case class Cmp(operand1: Operand, operand2: Operand) extends Instr {
    def toAsm: String = s"cmp ${operand1.toAsm}, ${operand2.toAsm}"
  }

  /** Represents a TEST instruction.
    * @param operand1
    *   The first operand.
    * @param operand2
    *   The second operand.
    */
  case class Test(operand1: Operand, operand2: Operand) extends Instr {
    def toAsm: String = s"test ${operand1.toAsm}, ${operand2.toAsm}"
  }

  // Control Flow with Labels
  /** Represents a JMP instruction.
    * @param label
    *   The label to jump to.
    */
  case class Jmp(label: Label) extends Instr {
    def toAsm: String = s"jmp ${label.name}"
  }

  /** Represents a JZ instruction.
    * @param label
    *   The label to jump to if zero.
    */
  case class Jz(label: Label) extends Instr {
    def toAsm: String = s"jz ${label.name}"
  }

  /** Represents a JNZ instruction.
    * @param label
    *   The label to jump to if not zero.
    */
  case class Jnz(label: Label) extends Instr {
    def toAsm: String = s"jnz ${label.name}"
  }

  /** Represents a CALL instruction.
    * @param label
    *   The label to call.
    */
  case class Call(func: Either[String, Label]) extends Instr {
    def toAsm: String = func match {
      case Left(f)  => s"call $f"
      case Right(l) => s"call ${l.name}"
    }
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
    def apply(func: String): Call = Call(Left(func))
    def apply(label: Label): Call = Call(Right(label))
  }

  /** Represents a RET instruction.
    */
  case object Ret extends Instr {
    def toAsm: String = "ret"
  }

  // System & Misc
  /** Represents a NOP instruction.
    */
  case object Nop extends Instr {
    def toAsm: String = "nop"
  }

  /** Represents a HLT instruction.
    */
  case object Hlt extends Instr {
    def toAsm: String = "hlt"
  }
}

sealed trait Directive extends Instr

object Directive {

  /** Represents an Intel syntax directive in assembly language.
    *
    * @param additional
    *   Additional options or parameters for the Intel syntax directive.
    */
  case class IntelSyntax(additional: String) extends Directive {
    override def toAsm: String = s".intel_syntax $additional"
  }

  /** Represents a section directive.
    * @param section
    *   The section name.
    */
  case class Section(section: String) extends Directive {
    override def toAsm: String = s".section $section"
  }

  /** Represents a global directive.
    * @param symbol
    *   The symbol name.
    */
  case class Global(symbol: String) extends Directive {
    override def toAsm: String = s".global $symbol"
  }

  /** Represents an extern directive.
    * @param symbol
    *   The symbol name.
    */
  case class Extern(symbol: String) extends Directive {
    override def toAsm: String = s".extern $symbol"
  }

  /** Represents an align directive.
    * @param alignment
    *   The alignment value.
    */
  case class Align(alignment: Int) extends Directive {
    override def toAsm: String = s".align $alignment"
  }

  /** Represents a byte directive.
    * @param value
    *   The byte value.
    */
  case class Byte(value: Int) extends Directive {
    override def toAsm: String = s".byte $value"
  }

  /** Represents a int directive.
    * @param value
    *   The int value.
    */
  case class IntDir(value: Int) extends Directive {
    override def toAsm: String = s".int $value"
  }

  /** Represents an ascii directive.
    * @param str
    *   The ASCII string.
    */
  case class Ascii(str: String) extends Directive {
    override def toAsm: String = s".ascii \"$str\""
  }

  /** Represents an asciz directive.
    * @param str
    *   The null-terminated ASCII string.
    */
  case class Asciz(str: String) extends Directive {
    override def toAsm: String = s".asciz \"$str\""
  }

  /** Represents a `.text` directive in assembly language. This class extends
    * the `Directive` class and overrides the `toAsm` method to return the
    * string representation of the `.text` directive.
    */
  case object Text extends Directive {
    override def toAsm: String = s".text"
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
def prettyPrint(instrs: Seq[Instr]): String =
  instrs.map(_.toAsm).mkString("\n")
