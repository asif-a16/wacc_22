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
    */
  def prettyInstr[T <: Reg[T]](i: Instr[T]): String = {
    val instrStr = prettyInstrName(i) + (i match {
      case l: Label[T]     => s"${l.n}:"
      case m: Move[T]      => prettyOpM(m.d, m.s)
      case Push(src)       => prettyOp1(src)
      case Pop(dst)        => prettyOp1(dst)
      case u: UnOp[T]      => prettyOp1(u.d)
      case b: BinOp[T]     => prettyOp2(b.d, b.s)
      case IDiv(src, ctl)  => prettyOpC(src, ctl)
      case c: Compare[T]   => prettyOp2(c.fst, c.snd)
      case j: Jump[T]      => prettyOpL(j.label)
      case f: Flag[T]      => prettyOp1(f.d)
      case Call(l, _)      => prettyOpL(l)
      case d: Directive[?] => d.asAsm
      case _               => ""
    })
    if (i.isInstanceOf[Label[T]]) instrStr else s"  $instrStr"
  }

  /** Converts an instruction to its pretty-printed string representation.
    *
    * @param i
    *   The instruction to be converted.
    * @tparam T
    *   The type of the register.
    * @return
    *   A string representing the pretty-printed instruction.
    */
  def prettyInstrName[T <: Reg[T]](i: Instr[T]): String = "" + (i match {
    // Moves
    case Mov(dst, src, _) =>
      if (
        !dst.isInstanceOf[MemoryOperand[T]]
        && dst.getSize > src.getSize
        && !(src.isInstanceOf[Operand.Imm[T]] && src
          .asInstanceOf[Operand.Imm[T]]
          .value == 0)
      ) "movzx"
      else "mov"
    case CMovNe(_, _) => "cmovne"
    case CMovl(_, _)  => "cmovl"
    case CMovGe(_, _) => "cmovge"
    case Push(_)      => "push"
    case Pop(_)       => "pop"
    case Lea(_, _)    => "lea"

    // Arithmetic & Logic
    case Add(_, _, _)  => "add"
    case Sub(_, _)     => "sub"
    case IMul(_, _, _) => "imul"
    case And(_, _)     => "and"
    case Or(_, _)      => "or"
    case Xor(_, _)     => "xor"
    case Shl(_, _)     => "shl"
    case Shr(_, _)     => "shr"
    case IDiv(_, _)    => "idiv"
    case Not(_)        => "not"
    case Neg(_)        => "neg"
    case Inc(_)        => "inc"
    case Dec(_)        => "dec"

    // Comparisons
    case Cmp(_, _)  => "cmp"
    case Test(_, _) => "test"

    // Jumps
    case j: Jump[_] => j.jump

    // Flags
    case Sete(_)  => "sete"
    case Setne(_) => "setne"
    case Setg(_)  => "setg"
    case Setl(_)  => "setl"
    case Setge(_) => "setge"
    case Setle(_) => "setle"
    case Setz(_)  => "setz"

    // Conversion
    case Conv(dest) =>
      dest.getSize match {
        case Size.BYTE  => "cbw"
        case Size.WORD  => "cqw"
        case Size.DWORD => "cwd"
        case Size.QWORD => "cdq"
      }

    // Functions
    case Call(_, _) => "call"
    case Ret()      => "ret"

    // Directives
    case Comment(s) => s"# $s"

    case _ => ""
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

  /** Generates a pretty-printed string representation of an operand with a
    * control operand.
    *
    * @param op
    *   The operand to be pretty-printed.
    * @param ctl
    *   The control operand used to determine the size of the operand.
    * @tparam T
    *   The type of the operand, which must be a subtype of Reg[T].
    * @return
    *   A string representation of the operand with the appropriate size.
    */
  def prettyOpC[T <: Reg[T]](op: Operand[T], ctl: Operand[T]): String =
    s" ${prettyOp(op match {
        case r: RealReg => r.forceSize(ctl.getSize).asInstanceOf[Operand[T]]
        case _          => op
      })}"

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

  /** Generates a pretty-printed string representation of an operation involving
    * two operands.
    *
    * @param dest
    *   The destination operand, which can be a register or memory type.
    * @param src
    *   The source operand, which can be a register or immediate value.
    * @tparam T
    *   The type of the register.
    * @return
    *   A string representing the operation in assembly-like syntax.
    */
  def prettyOpM[T <: Reg[T]](dest: Operand[T], src: Operand[T]): String =
    (dest, src) match {
      case (MType(inner), src: Reg[T]) =>
        s" ${src.getSize.toAsm} ptr ${prettyOp(dest)}, ${prettyOp(src)}"
      case (MType(inner), src: Imm[T]) =>
        s" ${src.getSize.toAsm} ptr ${prettyOp(dest)}, ${prettyOp(src)}"
      case (dst: Reg[T], MType(inner)) =>
        s" ${prettyOp(dst)}, ${dst.getSize.toAsm} ptr ${prettyOp(inner)}"
      case _ => s" ${prettyOp(dest)}, ${prettyOp(src)}"
    }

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
      s"[${prettyOp(b)} + ${prettyOp(i)} * ${prettyOp(s)}]${prettyOff(x)}"

    case _ => ""
  }

  /** Converts an optional value of type `Option[Either[Imm[T], Label[T]]]` to a
    * string representation.
    *
    * This is used to represent an optional offset in a memory operand.
    *
    * @param x
    *   An optional value that can either be an immediate value (`Imm[T]`) or a
    *   label (`Label[T]`).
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
  instrs.map(PrettyPrinter.prettyInstr).mkString("\n") + "\n"
