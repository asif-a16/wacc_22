package wacc.decompiler.ast

type Pos = (Int, Int)

protected trait DeASTLeaf {
  val pos: Pos = (0, 0)
}

/** Represents an operand in the decompiler AST.
  */
sealed trait DeOperand extends DeASTLeaf

/** Represents a destination operand in the decompiler AST.
  */
sealed trait DeDst extends DeOperand

/** Represents an immediate value operand.
  * @param value
  *   the immediate value
  * @param pos
  *   the position in the source code
  */
case class DeImm(value: Int)(override val pos: Pos) extends DeOperand

/** Represents a register operand.
  * @param name
  *   the name of the register
  * @param pos
  *   the position in the source code
  */
case class DeReg(name: String)(override val pos: Pos) extends DeDst

/** Represents a memory operand.
  * @param reg
  *   the base register
  * @param index
  *   the index register
  * @param scale
  *   the scale factor
  * @param offset
  *   the offset value
  * @param pos
  *   the position in the source code
  */
case class DeMem(
    reg: DeReg,
    index: DeReg,
    scale: Int = 1,
    offset: Either[DeImm, DeLabel]
)(override val pos: Pos)
    extends DeDst

/** Represents an instruction in the decompiler AST.
  */
sealed trait DeInstr extends DeASTLeaf

/** Represents a move instruction.
  * @param dst
  *   the destination operand
  * @param src
  *   the source operand
  */
sealed trait DeMove(val dst: DeDst, val src: DeOperand) extends DeInstr

/** Represents a label in the decompiler AST.
  * @param name
  *   the name of the label
  * @param pos
  *   the position in the source code
  */
case class DeLabel(name: String)(override val pos: Pos) extends DeInstr

/** Represents a move instruction.
  * @param d
  *   the destination operand
  * @param s
  *   the source operand
  * @param pos
  *   the position in the source code
  */
case class DeMov(d: DeDst, s: DeOperand)(override val pos: Pos)
    extends DeMove(d, s)

/** Represents a conditional move instruction (move if not equal).
  * @param d
  *   the destination operand
  * @param s
  *   the source operand
  * @param pos
  *   the position in the source code
  */
case class DeCMovNe(d: DeDst, s: DeOperand)(override val pos: Pos)
    extends DeMove(d, s)

/** Represents a conditional move instruction (move if less).
  * @param d
  *   the destination operand
  * @param s
  *   the source operand
  * @param pos
  *   the position in the source code
  */
case class DeCMovL(d: DeDst, s: DeOperand)(override val pos: Pos)
    extends DeMove(d, s)

/** Represents a move instruction (move if greater or equal).
  * @param d
  *   the destination operand
  * @param s
  *   the source operand
  * @param pos
  *   the position in the source code
  */
case class DeMovGe(d: DeDst, s: DeOperand)(override val pos: Pos)
    extends DeMove(d, s)

/** Represents a push instruction.
  * @param src
  *   the source operand
  * @param pos
  *   the position in the source code
  */
case class Push(src: DeOperand)(override val pos: Pos) extends DeInstr

/** Represents a pop instruction.
  * @param dst
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class Pop(dst: DeDst)(override val pos: Pos) extends DeInstr

/** Represents a load effective address instruction.
  * @param d
  *   the destination operand
  * @param s
  *   the source memory operand
  * @param pos
  *   the position in the source code
  */
case class DeLea(d: DeDst, s: DeMem)(override val pos: Pos) extends DeMove(d, s)

/** Represents a binary operation instruction.
  * @param dst
  *   the destination operand
  * @param src
  *   the source operand
  */
sealed trait DeBinOp(val dst: DeDst, val src: DeOperand) extends DeInstr

/** Represents a unary operation instruction.
  * @param dst
  *   the destination operand
  */
sealed trait DeUnOp(val dst: DeDst) extends DeInstr

/** Represents an addition instruction.
  * @param d
  *   the destination operand
  * @param s
  *   the source operand
  * @param pos
  *   the position in the source code
  */
case class DeAdd(d: DeDst, s: DeOperand)(override val pos: Pos)
    extends DeBinOp(d, s)

/** Represents a subtraction instruction.
  * @param d
  *   the destination operand
  * @param s
  *   the source operand
  * @param pos
  *   the position in the source code
  */
case class DeSub(d: DeDst, s: DeOperand)(override val pos: Pos)
    extends DeBinOp(d, s)

/** Represents a signed multiplication instruction.
  * @param d
  *   the destination operand
  * @param s
  *   the source operand
  * @param pos
  *   the position in the source code
  */
case class DeIMul(d: DeDst, s: DeOperand)(override val pos: Pos)
    extends DeBinOp(d, s)

/** Represents a bitwise AND instruction.
  * @param d
  *   the destination operand
  * @param s
  *   the source operand
  * @param pos
  *   the position in the source code
  */
case class DeAnd(d: DeDst, s: DeOperand)(override val pos: Pos)
    extends DeBinOp(d, s)

/** Represents a bitwise OR instruction.
  * @param d
  *   the destination operand
  * @param s
  *   the source operand
  * @param pos
  *   the position in the source code
  */
case class DeOr(d: DeDst, s: DeOperand)(override val pos: Pos)
    extends DeBinOp(d, s)

/** Represents a bitwise XOR instruction.
  * @param d
  *   the destination operand
  * @param s
  *   the source operand
  * @param pos
  *   the position in the source code
  */
case class DeXor(d: DeDst, s: DeOperand)(override val pos: Pos)
    extends DeBinOp(d, s)

/** Represents an increment instruction.
  * @param d
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class DeInc(d: DeDst)(override val pos: Pos) extends DeUnOp(d)

/** Represents a decrement instruction.
  * @param d
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class DeDec(d: DeDst)(override val pos: Pos) extends DeUnOp(d)

/** Represents a shift left instruction.
  * @param d
  *   the destination operand
  * @param s
  *   the source operand
  * @param pos
  *   the position in the source code
  */
case class DeShl(d: DeDst, s: DeOperand)(override val pos: Pos)
    extends DeBinOp(d, s)

/** Represents a shift right instruction.
  * @param d
  *   the destination operand
  * @param s
  *   the source operand
  * @param pos
  *   the position in the source code
  */
case class DeShr(d: DeDst, s: DeOperand)(override val pos: Pos)
    extends DeBinOp(d, s)

/** Represents a signed division instruction.
  * @param src
  *   the source operand
  * @param pos
  *   the position in the source code
  */
case class DeIDiv(src: DeOperand)(override val pos: Pos) extends DeInstr

/** Represents a bitwise NOT instruction.
  * @param d
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class DeNot(d: DeDst)(override val pos: Pos) extends DeUnOp(d)

/** Represents a negation instruction.
  * @param d
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class DeNeg(d: DeDst)(override val pos: Pos) extends DeUnOp(d)

/** Represents a comparison instruction.
  * @param src1
  *   the first source operand
  * @param src2
  *   the second source operand
  */
sealed trait DeComapre(val src1: DeOperand, val src2: DeOperand) extends DeInstr

/** Represents a compare instruction.
  * @param s1
  *   the first source operand
  * @param s2
  *   the second source operand
  * @param pos
  *   the position in the source code
  */
case class DeCmp(s1: DeOperand, s2: DeOperand)(override val pos: Pos)
    extends DeComapre(s1, s2)

/** Represents a test instruction.
  * @param s1
  *   the first source operand
  * @param s2
  *   the second source operand
  * @param pos
  *   the position in the source code
  */
case class DeTest(s1: DeOperand, s2: DeOperand)(override val pos: Pos)
    extends DeComapre(s1, s2)

/** Represents a jump instruction.
  * @param label
  *   the target label
  */
sealed trait DeJump(val label: DeLabel) extends DeInstr

/** Represents an unconditional jump instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJmp(l: DeLabel)(override val pos: Pos) extends DeJump(l)

/** Represents a jump if zero instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJz(l: DeLabel)(override val pos: Pos) extends DeJump(l)

/** Represents a jump if not zero instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJnz(l: DeLabel)(override val pos: Pos) extends DeJump(l)

/** Represents a jump if overflow instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJo(l: DeLabel)(override val pos: Pos) extends DeJump(l)

/** Represents a jump if greater instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJg(l: DeLabel)(override val pos: Pos) extends DeJump(l)

/** Represents a jump if less instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJl(l: DeLabel)(override val pos: Pos) extends DeJump(l)

/** Represents a jump if above instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJa(l: DeLabel)(override val pos: Pos) extends DeJump(l)

/** Represents a jump if below instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJb(l: DeLabel)(override val pos: Pos) extends DeJump(l)

/** Represents a jump if equal instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJe(l: DeLabel)(override val pos: Pos) extends DeJump(l)

/** Represents a jump if not equal instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJne(l: DeLabel)(override val pos: Pos) extends DeJump(l)

/** Represents a jump if greater or equal instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJge(l: DeLabel)(override val pos: Pos) extends DeJump(l)

/** Represents a jump if less or equal instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJle(l: DeLabel)(override val pos: Pos) extends DeJump(l)

/** Represents a flag setting instruction.
  * @param dst
  *   the destination operand
  */
sealed trait Flag(val dst: DeDst) extends DeInstr

/** Represents a set if equal instruction.
  * @param d
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class DeSete(d: DeDst)(override val pos: Pos) extends Flag(d)

/** Represents a set if zero instruction.
  * @param d
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class DeSetz(d: DeDst)(override val pos: Pos) extends Flag(d)

/** Represents a conversion instruction.
  * @param pos
  *   the position in the source code
  */
case class DeConv()(override val pos: Pos) extends DeInstr

/** Represents a call instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeCall(l: DeLabel)(override val pos: Pos) extends DeInstr

/** Represents a return instruction.
  * @param pos
  *   the position in the source code
  */
case class DeRet()(override val pos: Pos) extends DeInstr
