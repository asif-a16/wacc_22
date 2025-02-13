package wacc.backend

sealed trait ASM {
  def toAsm: String
}

// Operands
sealed trait Operand extends ASM
sealed trait MemoryOperand extends Operand

object Operand {

  case class Register(name: String) extends Operand {
    override def toAsm: String = name
  }

  case class Immediate(value: Int) extends Operand {
    override def toAsm: String = s"$${value}" // Intel-style immediate
  }

// Advanced Memory Access

  case class Memory(address: Int) extends MemoryOperand {
    override def toAsm: String = s"[0x${address.toHexString}]"
  }

// Memory Addressing Modes
  case class MemoryBase(base: Register, offset: Option[Int] = None)
      extends MemoryOperand {
    override def toAsm: String = offset match {
      case Some(o) => s"[${base.toAsm} + $o]"
      case None    => s"[${base.toAsm}]"
    }
  }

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

// Labels
case class Label(name: String) extends ASM {
  override def toAsm: String = s"$name:"
}

// Instructions
sealed trait Instruction extends ASM

object Instruction {

// Data Movement
  case class Mov(dest: Operand, src: Operand) extends Instruction {
    def toAsm: String = s"mov ${dest.toAsm}, ${src.toAsm}"
  }

  case class Push(src: Operand) extends Instruction {
    def toAsm: String = s"push ${src.toAsm}"
  }

  case class Pop(dest: Operand) extends Instruction {
    def toAsm: String = s"pop ${dest.toAsm}"
  }

  case class Lea(dest: Operand.Register, src: MemoryOperand) extends Instruction {
    def toAsm: String = s"lea ${dest.toAsm}, ${src.toAsm}"
  }

// Arithmetic & Logic
  case class Add(dest: Operand, src: Operand) extends Instruction {
    def toAsm: String = s"add ${dest.toAsm}, ${src.toAsm}"
  }

  case class Sub(dest: Operand, src: Operand) extends Instruction {
    def toAsm: String = s"sub ${dest.toAsm}, ${src.toAsm}"
  }

  case class Mul(src: Operand) extends Instruction {
    def toAsm: String = s"mul ${src.toAsm}"
  }

  case class IMul(src: Operand, optDest: Option[Operand] = None)
      extends Instruction {
    def toAsm: String = optDest match {
      case Some(dest) => s"imul ${dest.toAsm}, ${src.toAsm}"
      case None       => s"imul ${src.toAsm}"
    }
  }

  case class Div(src: Operand) extends Instruction {
    def toAsm: String = s"div ${src.toAsm}"
  }

  case class IDiv(src: Operand) extends Instruction {
    def toAsm: String = s"idiv ${src.toAsm}"
  }

  case class Inc(dest: Operand) extends Instruction {
    def toAsm: String = s"inc ${dest.toAsm}"
  }

  case class Dec(dest: Operand) extends Instruction {
    def toAsm: String = s"dec ${dest.toAsm}"
  }

// Bitwise & Shift
  case class And(dest: Operand, src: Operand) extends Instruction {
    def toAsm: String = s"and ${dest.toAsm}, ${src.toAsm}"
  }

  case class Or(dest: Operand, src: Operand) extends Instruction {
    def toAsm: String = s"or ${dest.toAsm}, ${src.toAsm}"
  }

  case class Xor(dest: Operand, src: Operand) extends Instruction {
    def toAsm: String = s"xor ${dest.toAsm}, ${src.toAsm}"
  }

  case class Not(dest: Operand) extends Instruction {
    def toAsm: String = s"not ${dest.toAsm}"
  }

  case class Neg(dest: Operand) extends Instruction {
    def toAsm: String = s"neg ${dest.toAsm}"
  }

  case class Shl(dest: Operand, count: Operand) extends Instruction {
    def toAsm: String = s"shl ${dest.toAsm}, ${count.toAsm}"
  }

  case class Shr(dest: Operand, count: Operand) extends Instruction {
    def toAsm: String = s"shr ${dest.toAsm}, ${count.toAsm}"
  }

// Comparison & Test
  case class Cmp(operand1: Operand, operand2: Operand) extends Instruction {
    def toAsm: String = s"cmp ${operand1.toAsm}, ${operand2.toAsm}"
  }

  case class Test(operand1: Operand, operand2: Operand) extends Instruction {
    def toAsm: String = s"test ${operand1.toAsm}, ${operand2.toAsm}"
  }

// Control Flow with Labels
  case class Jmp(label: Label) extends Instruction {
    def toAsm: String = s"jmp ${label.name}"
  }

  case class Jz(label: Label) extends Instruction {
    def toAsm: String = s"jz ${label.name}"
  }

  case class Jnz(label: Label) extends Instruction {
    def toAsm: String = s"jnz ${label.name}"
  }

  case class Call(label: Label) extends Instruction {
    def toAsm: String = s"call ${label.name}"
  }

  case object Ret extends Instruction {
    def toAsm: String = "ret"
  }

// System & Misc
  case object Nop extends Instruction {
    def toAsm: String = "nop"
  }

  case object Hlt extends Instruction {
    def toAsm: String = "hlt"
  }
}
