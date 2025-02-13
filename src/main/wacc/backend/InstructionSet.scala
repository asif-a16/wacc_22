package wacc.backend

/**
 * Represents an assembly language instruction or operand.
 */
sealed trait ASM {
  def toAsm: String
}

/**
 * Represents an operand in an assembly instruction.
 */
sealed trait Operand extends ASM

/**
 * Represents a memory operand in an assembly instruction.
 */
sealed trait MemoryOperand extends Operand

object Operand {

  /**
   * Represents a register operand.
   * @param name The name of the register.
   */
  case class Register(name: String) extends Operand {
    override def toAsm: String = name
  }

  /**
   * Represents an immediate value operand.
   * @param value The immediate value.
   */
  case class Immediate(value: Int) extends Operand {
    override def toAsm: String = s"$${value}" // Intel-style immediate
  }

  /**
   * Represents a memory address operand.
   * @param address The memory address.
   */
  case class Memory(address: Int) extends MemoryOperand {
    override def toAsm: String = s"[0x${address.toHexString}]"
  }

  // Memory Addressing Modes
  /**
   * Represents a memory operand with a base register and optional offset.
   * @param base The base register.
   * @param offset The optional offset.
   */
  case class MemoryBase(base: Register, offset: Option[Int] = None)
      extends MemoryOperand {
    override def toAsm: String = offset match {
      case Some(o) => s"[${base.toAsm} + $o]"
      case None    => s"[${base.toAsm}]"
    }
  }

  /**
   * Represents a memory operand with a base register, index register, scale, and optional offset.
   * @param base The base register.
   * @param index The index register.
   * @param scale The scale factor.
   * @param offset The optional offset.
   */
  case class MemoryBaseIndex(
      base: Register,
      index: Register,
      scale: Int = 1,
      offset: Option[Int] = None
  ) extends MemoryOperand {
    override def toAsm: String = {
      val basePart = s"[${base.toAsm} + ${index.toAsm} * $scale]"
      offset match {
        case Some(o) => s"$basePart + $o"
        case None    => basePart
      }
    }
  }
}

/**
 * Represents a label in assembly code.
 * @param name The name of the label.
 */
case class Label(name: String) extends ASM {
  override def toAsm: String = s"$name:"
}

// Instructions
/**
 * Represents an assembly instruction.
 */
sealed trait Instruction extends ASM

object Instruction {

  // Data Movement
  /**
   * Represents a MOV instruction.
   * @param dest The destination operand.
   * @param src The source operand.
   */
  case class Mov(dest: Operand, src: Operand) extends Instruction {
    def toAsm: String = s"mov ${dest.toAsm}, ${src.toAsm}"
  }

  /**
   * Represents a PUSH instruction.
   * @param src The source operand.
   */
  case class Push(src: Operand) extends Instruction {
    def toAsm: String = s"push ${src.toAsm}"
  }

  /**
   * Represents a POP instruction.
   * @param dest The destination operand.
   */
  case class Pop(dest: Operand) extends Instruction {
    def toAsm: String = s"pop ${dest.toAsm}"
  }

  /**
   * Represents a LEA instruction.
   * @param dest The destination register.
   * @param src The source memory operand.
   */
  case class Lea(dest: Operand.Register, src: MemoryOperand)
      extends Instruction {
    def toAsm: String = s"lea ${dest.toAsm}, ${src.toAsm}"
  }

  // Arithmetic & Logic
  /**
   * Represents an ADD instruction.
   * @param dest The destination operand.
   * @param src The source operand.
   */
  case class Add(dest: Operand, src: Operand) extends Instruction {
    def toAsm: String = s"add ${dest.toAsm}, ${src.toAsm}"
  }

  /**
   * Represents a SUB instruction.
   * @param dest The destination operand.
   * @param src The source operand.
   */
  case class Sub(dest: Operand, src: Operand) extends Instruction {
    def toAsm: String = s"sub ${dest.toAsm}, ${src.toAsm}"
  }

  /**
   * Represents a MUL instruction.
   * @param src The source operand.
   */
  case class Mul(src: Operand) extends Instruction {
    def toAsm: String = s"mul ${src.toAsm}"
  }

  /**
   * Represents an IMUL instruction.
   * @param src The source operand.
   * @param optDest The optional destination operand.
   */
  case class IMul(src: Operand, optDest: Option[Operand] = None)
      extends Instruction {
    def toAsm: String = optDest match {
      case Some(dest) => s"imul ${dest.toAsm}, ${src.toAsm}"
      case None       => s"imul ${src.toAsm}"
    }
  }

  /**
   * Represents a DIV instruction.
   * @param src The source operand.
   */
  case class Div(src: Operand) extends Instruction {
    def toAsm: String = s"div ${src.toAsm}"
  }

  /**
   * Represents an IDIV instruction.
   * @param src The source operand.
   */
  case class IDiv(src: Operand) extends Instruction {
    def toAsm: String = s"idiv ${src.toAsm}"
  }

  /**
   * Represents an INC instruction.
   * @param dest The destination operand.
   */
  case class Inc(dest: Operand) extends Instruction {
    def toAsm: String = s"inc ${dest.toAsm}"
  }

  /**
   * Represents a DEC instruction.
   * @param dest The destination operand.
   */
  case class Dec(dest: Operand) extends Instruction {
    def toAsm: String = s"dec ${dest.toAsm}"
  }

  // Bitwise & Shift
  /**
   * Represents an AND instruction.
   * @param dest The destination operand.
   * @param src The source operand.
   */
  case class And(dest: Operand, src: Operand) extends Instruction {
    def toAsm: String = s"and ${dest.toAsm}, ${src.toAsm}"
  }

  /**
   * Represents an OR instruction.
   * @param dest The destination operand.
   * @param src The source operand.
   */
  case class Or(dest: Operand, src: Operand) extends Instruction {
    def toAsm: String = s"or ${dest.toAsm}, ${src.toAsm}"
  }

  /**
   * Represents an XOR instruction.
   * @param dest The destination operand.
   * @param src The source operand.
   */
  case class Xor(dest: Operand, src: Operand) extends Instruction {
    def toAsm: String = s"xor ${dest.toAsm}, ${src.toAsm}"
  }

  /**
   * Represents a NOT instruction.
   * @param dest The destination operand.
   */
  case class Not(dest: Operand) extends Instruction {
    def toAsm: String = s"not ${dest.toAsm}"
  }

  /**
   * Represents a NEG instruction.
   * @param dest The destination operand.
   */
  case class Neg(dest: Operand) extends Instruction {
    def toAsm: String = s"neg ${dest.toAsm}"
  }

  /**
   * Represents a SHL instruction.
   * @param dest The destination operand.
   * @param count The count operand.
   */
  case class Shl(dest: Operand, count: Operand) extends Instruction {
    def toAsm: String = s"shl ${dest.toAsm}, ${count.toAsm}"
  }

  /**
   * Represents a SHR instruction.
   * @param dest The destination operand.
   * @param count The count operand.
   */
  case class Shr(dest: Operand, count: Operand) extends Instruction {
    def toAsm: String = s"shr ${dest.toAsm}, ${count.toAsm}"
  }

  // Comparison & Test
  /**
   * Represents a CMP instruction.
   * @param operand1 The first operand.
   * @param operand2 The second operand.
   */
  case class Cmp(operand1: Operand, operand2: Operand) extends Instruction {
    def toAsm: String = s"cmp ${operand1.toAsm}, ${operand2.toAsm}"
  }

  /**
   * Represents a TEST instruction.
   * @param operand1 The first operand.
   * @param operand2 The second operand.
   */
  case class Test(operand1: Operand, operand2: Operand) extends Instruction {
    def toAsm: String = s"test ${operand1.toAsm}, ${operand2.toAsm}"
  }

  // Control Flow with Labels
  /**
   * Represents a JMP instruction.
   * @param label The label to jump to.
   */
  case class Jmp(label: Label) extends Instruction {
    def toAsm: String = s"jmp ${label.name}"
  }

  /**
   * Represents a JZ instruction.
   * @param label The label to jump to if zero.
   */
  case class Jz(label: Label) extends Instruction {
    def toAsm: String = s"jz ${label.name}"
  }

  /**
   * Represents a JNZ instruction.
   * @param label The label to jump to if not zero.
   */
  case class Jnz(label: Label) extends Instruction {
    def toAsm: String = s"jnz ${label.name}"
  }

  /**
   * Represents a CALL instruction.
   * @param label The label to call.
   */
  case class Call(label: Label) extends Instruction {
    def toAsm: String = s"call ${label.name}"
  }

  /**
   * Represents a RET instruction.
   */
  case object Ret extends Instruction {
    def toAsm: String = "ret"
  }

  // System & Misc
  /**
   * Represents a NOP instruction.
   */
  case object Nop extends Instruction {
    def toAsm: String = "nop"
  }

  /**
   * Represents a HLT instruction.
   */
  case object Hlt extends Instruction {
    def toAsm: String = "hlt"
  }
}

/**
 * Converts a sequence of `Instruction` objects to their assembly language representation
 * and concatenates them into a single string with each instruction on a new line.
 *
 * @param instrs A sequence of `Instruction` objects to be converted to assembly language.
 * @return A string containing the assembly language representation of the instructions,
 *         with each instruction separated by a newline character.
 */
def prettyPrint(instrs: Seq[Instruction]): String =
    instrs.map(_.toAsm).mkString("\n")
