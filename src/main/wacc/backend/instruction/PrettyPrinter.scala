package wacc.backend

import wacc.backend.Instr._

object PrettyPrinter {

  def prettyInstr[T <: Reg[T]](i: Instr[T]): String = i match {
    case _ => ???
  }

  def prettyInstrName[T <: Reg[T]](i: Instr[T]): String = i match {
    // Moves
    case Mov(_, _, _) => "mov"
    case CMovNe(_, _) => "cmovne"
    case CMovl(_, _)  => "cmovl"
    case CMovGe(_, _) => "cmovge"
    case Push(_)      => "push"
    case Pop(_)       => "pop"
    case Lea(_, _)    => "lea"

    // Arithmetic & Logic
    case Add(_, _)  => "add"
    case Sub(_, _)  => "sub"
    case IMul(_, _) => "imul"
    case And(_, _)  => "and"
    case Or(_, _)   => "or"
    case Xor(_, _)  => "xor"
    case Shl(_, _)  => "shl"
    case Shr(_, _)  => "shr"
    case IDiv(_, _) => "idiv"
    case Not(_)     => "not"
    case Neg(_)     => "neg"

    // Comparisons
    case Cmp(_, _)  => "cmp"
    case Test(_, _) => "test"

    // Jumps
    case j: Jmp[_] => j.jump

    // Flags
    case Sete(_) => "sete"
    case Setz(_) => "setz"

    // Conversion
    case Conv(dest) => dest.getSize match {
      case Size.BYTE  => "cbw"
      case Size.WORD  => "cqw"
      case Size.DWORD => "cwd"
      case Size.QWORD => "cdq"
    }

    // Functions
    case Call(_) => "call"
    case Ret() => "ret"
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
  instrs.map(PrettyPrinter.prettyInstr).mkString("\n")
