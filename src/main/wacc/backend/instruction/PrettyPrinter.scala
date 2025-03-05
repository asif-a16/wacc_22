package wacc.backend

import wacc.backend.Instr._
import wacc.backend.GenericReg._
import wacc.backend.Operand._

object PrettyPrinter {

  /** Generates a pretty-printed string representation of an instruction.
    *
    * @param i
    *   The instruction to be pretty-printed.
    * @tparam T
    *   The type of the register.
    * @return
    *   A string representing the pretty-printed instruction.
    *
    * The function matches the instruction type and formats it accordingly:
    *   - `Label[T]`: Formats the label with its name.
    *   - `Move[T]`: Formats a move operation with destination and source.
    *   - `Push`: Formats a push operation with the source.
    *   - `Pop`: Formats a pop operation with the destination.
    *   - `UnOp[T]`: Formats a unary operation with the destination.
    *   - `BinOp[T]`: Formats a binary operation with destination and source.
    *   - `IDiv`: Formats an integer division operation with the source.
    *   - `Compare[T]`: Formats a compare operation with the first and second
    *     operands.
    *   - `Jump[T]`: Formats a jump operation with the label.
    *   - `Flag[T]`: Formats a flag operation with the destination.
    *   - `Conv`: Formats a conversion operation with the destination.
    *   - `Call`: Formats a call operation with the label.
    *   - Default case: Returns an empty string for unrecognized instructions.
    */
  def prettyInstr[T <: Reg[T]](i: Instr[T]): String =
    prettyInstrName(i) + (i match {
      case l: Label[T]   => s"${l.n}:"
      case m: Move[T]    => prettyOp2(m.d, m.s)
      case Push(src)     => prettyOp1(src)
      case Pop(dst)      => prettyOp1(dst)
      case u: UnOp[T]    => prettyOp1(u.d)
      case b: BinOp[T]   => prettyOp2(b.d, b.s)
      case IDiv(src, _)  => prettyOp1(src)
      case c: Compare[T] => prettyOp2(c.fst, c.snd)
      case j: Jump[T]    => prettyOpL(j.label)
      case f: Flag[T]    => prettyOp1(f.d)
      case Conv(dst)     => prettyOp1(dst)
      case Call(l)       => prettyOpL(l)
      case _             => ""
    })

  /** Converts an instruction to its pretty-printed string representation.
    *
    * @param i
    *   The instruction to be converted.
    * @tparam T
    *   The type of the register.
    * @return
    *   A string representing the pretty-printed instruction.
    *
    * The function handles the following instruction types:
    *   - Moves:
    *     - `Mov`: "mov"
    *     - `CMovNe`: "cmovne"
    *     - `CMovl`: "cmovl"
    *     - `CMovGe`: "cmovge"
    *     - `Push`: "push"
    *     - `Pop`: "pop"
    *     - `Lea`: "lea"
    *   - Arithmetic & Logic:
    *     - `Add`: "add"
    *     - `Sub`: "sub"
    *     - `IMul`: "imul"
    *     - `And`: "and"
    *     - `Or`: "or"
    *     - `Xor`: "xor"
    *     - `Shl`: "shl"
    *     - `Shr`: "shr"
    *     - `IDiv`: "idiv"
    *     - `Not`: "not"
    *     - `Neg`: "neg"
    *   - Comparisons:
    *     - `Cmp`: "cmp"
    *     - `Test`: "test"
    *   - Jumps:
    *     - `Jmp`: Uses the `jump` method of the `Jmp` instruction.
    *   - Flags:
    *     - `Sete`: "sete"
    *     - `Setz`: "setz"
    *   - Conversion:
    *     - `Conv`: Converts based on the destination size:
    *       - `Size.BYTE`: "cbw"
    *       - `Size.WORD`: "cqw"
    *       - `Size.DWORD`: "cwd"
    *       - `Size.QWORD`: "cdq"
    *   - Functions:
    *     - `Call`: "call"
    *     - `Ret`: "ret"
    *   - Default case: Returns a backspace character.
    */
  def prettyInstrName[T <: Reg[T]](i: Instr[T]): String = "  " + (i match {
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
    case Conv(dest) =>
      dest.getSize match {
        case Size.BYTE  => "cbw"
        case Size.WORD  => "cqw"
        case Size.DWORD => "cwd"
        case Size.QWORD => "cdq"
      }

    // Functions
    case Call(_) => "call"
    case Ret()   => "ret"

    case _ => "\b\b"
  })

  /** Formats a single operand for pretty printing.
    *
    * @param op
    *   the operand to format
    * @tparam T
    *   the type of the register
    * @return
    *   a formatted string representation of the operand
    */
  def prettyOp1[T <: Reg[T]](op: Operand[T]): String = s" ${prettyOp(op)}"

  /** Formats two operands for pretty printing.
    *
    * @param op1
    *   the first operand to format
    * @param op2
    *   the second operand to format
    * @tparam T
    *   the type of the register
    * @return
    *   a formatted string representation of the operands
    */
  def prettyOp2[T <: Reg[T]](op1: Operand[T], op2: Operand[T]): String =
    s" ${prettyOp(op1)}, ${prettyOp(op2)}"

  /** Formats a label for pretty printing.
    *
    * @param op
    *   the label to format
    * @tparam T
    *   the type of the register
    * @return
    *   a formatted string representation of the label
    */
  def prettyOpL[T <: Reg[T]](op: Label[T]): String = s" ${op.n}"

  /** Formats an operand for pretty printing.
    *
    * @param op
    *   the operand to format
    * @tparam T
    *   the type of the register
    * @return
    *   a formatted string representation of the operand
    */
  def prettyOp[T <: Reg[T]](op: Operand[T]): String = op match {

    // Register
    case Generic(i, s)       => s"r$i:${s.size}"
    case m: MappedGenericReg => prettyOp(m.reg)
    case r: RealReg          => r.getAsm

    // Operand
    case Imm(v, _) => v.toString()
    case MType(i)  => prettyOp(i)
    case MemoryBase(b, x) =>
      s"[${prettyOp(b)}${prettyOff(x)}]"
    case MemoryBaseIndex(b, i, s, x) =>
      s"[${prettyOp(b)} + ${prettyOp(i)} + ${prettyOp(s)}]${prettyOff(x)}"
  }

  /** Converts an optional value of type `Option[Either[Imm[T], Label[T]]]` to a
    * string representation.
    *
    * This is used to represent an optional offset in a memory operand.
    *
    * @param x
    *   An optional value that can either be an immediate value (`Imm[T]`) or a
    *   label (`Label[T]`).
    *   - If `x` is `Some(Left(o))`, the result will be " + " followed by the
    *     string representation of `o`.
    *   - If `x` is `Some(Right(l))`, the result will be " + " followed by the
    *     name of the label `l`.
    *   - If `x` is `None`, the result will be an empty string.
    * @tparam T
    *   The type parameter that extends `Reg[T]`.
    * @return
    *   A string representation of the optional value.
    */
  def prettyOff[T <: Reg[T]](x: Option[Either[Imm[T], Label[T]]]) = x match {
    case Some(Left(o))  => s" + ${prettyOp(o)}"
    case Some(Right(l)) => s" + ${l.n}"
    case None           => ""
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
def prettyPrint[T <: Reg[T]](instrs: Seq[Instr[T]]): String =
  instrs.map(PrettyPrinter.prettyInstr).mkString("\n")
