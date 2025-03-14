package wacc.decompiler.frontend

import wacc.util.bridges._

/** Represents a position in the source code as a tuple of two integers. The
  * first integer typically represents the line number, and the second integer
  * represents the column number.
  */
type Pos = (Int, Int)

/** A trait representing a leaf node in the DeAST (Decompiled Abstract Syntax
  * Tree). It contains a position (`pos`) which defaults to (0, 0).
  */
protected trait DeASTLeaf {
  val pos: Pos = (0, 0)
}

/*
 * ╔══════════════════════════════════════╗
 * ║                                      ║
 * ║               Operands               ║
 * ║                                      ║
 * ╚══════════════════════════════════════╝
 */

/** Represents an operand in the decompiler AST.
  */
sealed trait DeOperand extends DeASTLeaf

/** Represents a destination operand in the decompiler AST.
  *
  * @param repr
  *   the string representation of the operand
  */
sealed trait DeDst(val repr: String) extends DeOperand

/** Represents a memory operand in the decompiler AST.
  */
abstract class DeMem(repr: String) extends DeDst(s"m${repr}")

/** Represents an immediate value operand.
  * @param value
  *   the immediate value
  * @param pos
  *   the position in the source code
  */
case class DeImm(value: Int)(override val pos: Pos) extends DeOperand

/** Parser bridge for DeImm.
  */
object DeImm extends ParserBridgePos1[Int, DeImm]

/** Represents a register operand.
  * @param name
  *   the name of the register
  * @param pos
  *   the position in the source code
  */
case class DeReg(name: String)(override val pos: Pos) extends DeDst(name)

/** Parser bridge for DeReg.
  */
object DeReg extends ParserBridgePos1[String, DeReg]

/** Represents a memory operand with a register and an immediate offset.
  *
  * @param reg
  *   The register part of the memory operand.
  * @param offset
  *   The immediate offset part of the memory operand.
  * @param pos
  *   The position information for this operand.
  */
case class DeMem1(reg: DeReg, offset: DeImm)(override val pos: Pos)
    extends DeMem(s"1_${reg.repr}_${offset.value.toString().replace("-", "n")}")

/** Parser bridge for DeMem.
  */
object DeMem1 extends ParserBridgePos2[DeReg, DeImm, DeMem1]

/** Represents a memory operand with a register and a label string.
  *
  * @param reg
  *   The register associated with the memory label.
  * @param label
  *   The label string.
  * @param pos
  *   The position information.
  */
case class DeMemLabel(reg: DeReg, label: String)(override val pos: Pos)
    extends DeMem(s"l_${reg.repr}_${label}")

/** Parser bridge for DeMemLabel.
  */
object DeMemLabel extends ParserBridgePos2[DeReg, String, DeMemLabel]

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
case class DeMem2(
    reg: DeReg,
    index: DeReg,
    scale: DeImm,
    offset: DeImm
)(override val pos: Pos)
    extends DeMem(
      s"2_${reg.repr}_${index.repr}_${scale.value
          .toString()
          .replace("-", "n")}_${offset.value.toString().replace("-", "n")}"
    )

/** Parser bridge for DeMem.
  */
object DeMem2 extends ParserBridgePos4[DeReg, DeReg, DeImm, DeImm, DeMem2]

/** Represents an instruction in the decompiler AST.
  */
sealed trait DeInstr extends DeASTLeaf {

  /** @return
    *   a set of source operands for this instruction.
    */
  def srcs: Set[DeOperand] = Set.empty

  /** @return
    *   a set of destination operands for this instruction.
    */
  def dsts: Set[DeDst] = Set.empty
}

/** This sealed trait represents an entity that should be ignored during the
  * decompilation process.
  */
sealed trait DeIgnore

/*
 * ╔══════════════════════════════════════╗
 * ║                                      ║
 * ║              Directives              ║
 * ║                                      ║
 * ╚══════════════════════════════════════╝
 */

/** Represents a directive in the decompiler frontend.
  */
sealed trait DeDirective extends DeInstr

/** Represents an Intel syntax directive.
  *
  * @param additional
  *   Additional information for the Intel syntax.
  * @param pos
  *   The position of the directive in the source code.
  */
case class DeIntelSyntax(additional: String)(override val pos: Pos)
    extends DeDirective

/** Companion object for DeIntelSyntax providing a parser bridge.
  */
object DeIntelSyntax extends ParserBridgePos1[String, DeIntelSyntax]

/** Represents a section directive.
  *
  * @param section
  *   The name of the section.
  * @param pos
  *   The position of the directive in the source code.
  */
case class DeSection(section: String)(override val pos: Pos) extends DeDirective

/** Companion object for DeSection providing a parser bridge.
  */
object DeSection extends ParserBridgePos1[String, DeSection]

/** Represents a global symbol directive.
  *
  * @param symbol
  *   The name of the global symbol.
  * @param pos
  *   The position of the directive in the source code.
  */
case class DeGlobl(symbol: String)(override val pos: Pos) extends DeDirective

/** Companion object for DeGlobl providing a parser bridge.
  */
object DeGlobl extends ParserBridgePos1[String, DeGlobl]

/** Represents an integer directive.
  *
  * @param value
  *   The integer value.
  * @param pos
  *   The position of the directive in the source code.
  */
case class DeIntDir(value: Int)(override val pos: Pos) extends DeDirective

/** Companion object for DeIntDir providing a parser bridge.
  */
object DeIntDir extends ParserBridgePos1[Int, DeIntDir]

/** Represents an ASCII zero-terminated string directive.
  *
  * @param str
  *   The string value.
  * @param pos
  *   The position of the directive in the source code.
  */
case class DeAsciz(str: String)(override val pos: Pos) extends DeDirective

/** Companion object for DeAsciz providing a parser bridge.
  */
object DeAsciz extends ParserBridgePos1[String, DeAsciz]

/** Represents a text directive.
  *
  * @param pos
  *   The position of the directive in the source code.
  */
case class DeText(override val pos: Pos) extends DeDirective

/** Companion object for DeText providing a parser bridge.
  */
object DeText extends ParserBridgePos0[DeText]

/*
 * ╔══════════════════════════════════════╗
 * ║                                      ║
 * ║                Labels                ║
 * ║                                      ║
 * ╚══════════════════════════════════════╝
 */

/** Represents a label in the decompiler AST.
  * @param name
  *   the name of the label
  * @param pos
  *   the position in the source code
  */
case class DeLabel(name: String)(override val pos: Pos)
    extends DeInstr
    with DeIgnore

/** Parser bridge for DeLabel.
  */
object DeLabel extends ParserBridgePos1[String, DeLabel]

/*
 * ╔══════════════════════════════════════╗
 * ║                                      ║
 * ║            Moves & Loads             ║
 * ║                                      ║
 * ╚══════════════════════════════════════╝
 */

/** Represents a move instruction.
  * @param dst
  *   the destination operand
  * @param src
  *   the source operand
  */
sealed trait DeMove(val dst: DeDst, val src: DeOperand) extends DeInstr {
  override def srcs: Set[DeOperand] = Set(src)
  override def dsts: Set[DeDst] = Set(dst)
}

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

/** Parser bridge for DeMov.
  */
object DeMov extends ParserBridgePos2[DeDst, DeOperand, DeMov]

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

/** Parser bridge for DeCMovNe.
  */
object DeCMovNe extends ParserBridgePos2[DeDst, DeOperand, DeCMovNe]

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

/** Parser bridge for DeCMovL.
  */
object DeCMovL extends ParserBridgePos2[DeDst, DeOperand, DeCMovL]

/** Represents a move instruction (move if greater or equal).
  * @param d
  *   the destination operand
  * @param s
  *   the source operand
  * @param pos
  *   the position in the source code
  */
case class DeCMovGe(d: DeDst, s: DeOperand)(override val pos: Pos)
    extends DeMove(d, s)

/** Parser bridge for DeMovGe.
  */
object DeCMovGe extends ParserBridgePos2[DeDst, DeOperand, DeCMovGe]

/** Represents a push instruction.
  * @param src
  *   the source operand
  * @param pos
  *   the position in the source code
  */
case class DePush(src: DeOperand)(override val pos: Pos) extends DeInstr {
  override def srcs: Set[DeOperand] = Set(src)
}

/** Parser bridge for Push.
  */
object DePush extends ParserBridgePos1[DeOperand, DePush]

/** Represents a pop instruction.
  * @param dst
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class DePop(dst: DeDst)(override val pos: Pos) extends DeInstr {
  override def dsts: Set[DeDst] = Set(dst)
}

/** Parser bridge for Pop.
  */
object DePop extends ParserBridgePos1[DeDst, DePop]

/** Represents a load effective address instruction.
  * @param d
  *   the destination operand
  * @param s
  *   the source memory operand
  * @param pos
  *   the position in the source code
  */
case class DeLea(d: DeDst, s: DeMem)(override val pos: Pos) extends DeMove(d, s)

/** Parser bridge for DeLea.
  */
object DeLea extends ParserBridgePos2[DeDst, DeMem, DeLea]

/*
 * ╔══════════════════════════════════════╗
 * ║                                      ║
 * ║        Arithmetic Operations         ║
 * ║                                      ║
 * ╚══════════════════════════════════════╝
 */

/** Represents a binary operation instruction.
  * @param dst
  *   the destination operand
  * @param src
  *   the source operand
  */
sealed trait DeBinOp(val dst: DeDst, val src: DeOperand) extends DeInstr {
  override def srcs: Set[DeOperand] = Set(dst, src)
  override def dsts: Set[DeDst] = Set(dst)
}

/** Represents a unary operation instruction.
  * @param dst
  *   the destination operand
  */
sealed trait DeUnOp(val dst: DeDst) extends DeInstr {
  override def srcs: Set[DeOperand] = Set(dst)
  override def dsts: Set[DeDst] = Set(dst)
}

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

/** Parser bridge for DeAdd.
  */
object DeAdd extends ParserBridgePos2[DeDst, DeOperand, DeAdd]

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

/** Parser bridge for DeSub.
  */
object DeSub extends ParserBridgePos2[DeDst, DeOperand, DeSub]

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

/** Parser bridge for DeIMul.
  */
object DeIMul extends ParserBridgePos2[DeDst, DeOperand, DeIMul]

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

/** Parser bridge for DeAnd.
  */
object DeAnd extends ParserBridgePos2[DeDst, DeOperand, DeAnd]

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

/** Parser bridge for DeOr.
  */
object DeOr extends ParserBridgePos2[DeDst, DeOperand, DeOr]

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

/** Parser bridge for DeXor.
  */
object DeXor extends ParserBridgePos2[DeDst, DeOperand, DeXor]

/** Represents an increment instruction.
  * @param d
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class DeInc(d: DeDst)(override val pos: Pos) extends DeUnOp(d)

/** Parser bridge for DeInc.
  */
object DeInc extends ParserBridgePos1[DeDst, DeInc]

/** Represents a decrement instruction.
  * @param d
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class DeDec(d: DeDst)(override val pos: Pos) extends DeUnOp(d)

/** Parser bridge for DeDec.
  */
object DeDec extends ParserBridgePos1[DeDst, DeDec]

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

/** Parser bridge for DeShl.
  */
object DeShl extends ParserBridgePos2[DeDst, DeOperand, DeShl]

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

/** Parser bridge for DeShr.
  */
object DeShr extends ParserBridgePos2[DeDst, DeOperand, DeShr]

/** Represents a signed division instruction.
  * @param src
  *   the source operand
  * @param pos
  *   the position in the source code
  */
case class DeIDiv(src: DeOperand)(override val pos: Pos) extends DeInstr {
  override def dsts: Set[DeDst] = Set(DeReg("rax"), DeReg("rdx"))
  override def srcs: Set[DeOperand] = Set(DeReg("rax"), src)
}

/** Parser bridge for DeIDiv.
  */
object DeIDiv extends ParserBridgePos1[DeOperand, DeIDiv]

/** Represents a bitwise NOT instruction.
  * @param d
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class DeNot(d: DeDst)(override val pos: Pos) extends DeUnOp(d)

/** Parser bridge for DeNot.
  */
object DeNot extends ParserBridgePos1[DeDst, DeNot]

/** Represents a negation instruction.
  * @param d
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class DeNeg(d: DeDst)(override val pos: Pos) extends DeUnOp(d)

/** Parser bridge for DeNeg.
  */
object DeNeg extends ParserBridgePos1[DeDst, DeNeg]

/*
 * ╔══════════════════════════════════════╗
 * ║                                      ║
 * ║          Comparison & Test           ║
 * ║                                      ║
 * ╚══════════════════════════════════════╝
 */

/** Represents a comparison instruction.
  * @param src1
  *   the first source operand
  * @param src2
  *   the second source operand
  */
sealed trait DeComapre(val src1: DeOperand, val src2: DeOperand)
    extends DeInstr {
  override def srcs: Set[DeOperand] = Set(src1, src2)
}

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

/** Parser bridge for DeCmp.
  */
object DeCmp extends ParserBridgePos2[DeOperand, DeOperand, DeCmp]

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

/** Parser bridge for DeTest.
  */
object DeTest extends ParserBridgePos2[DeOperand, DeOperand, DeTest]

/*
 * ╔══════════════════════════════════════╗
 * ║                                      ║
 * ║                Jumps                 ║
 * ║                                      ║
 * ╚══════════════════════════════════════╝
 */

/** Represents a jump instruction.
  * @param label
  *   the target label
  */
sealed trait DeJump(val label: String) extends DeInstr

/** Represents an unconditional jump instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJmp(l: String)(override val pos: Pos) extends DeJump(l)

/** Parser bridge for DeJmp.
  */
object DeJmp extends ParserBridgePos1[String, DeJmp]

/** Represents a jump if zero instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJz(l: String)(override val pos: Pos) extends DeJump(l)

/** Parser bridge for DeJz.
  */
object DeJz extends ParserBridgePos1[String, DeJz]

/** Represents a jump if not zero instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJnz(l: String)(override val pos: Pos) extends DeJump(l)

/** Parser bridge for DeJnz.
  */
object DeJnz extends ParserBridgePos1[String, DeJnz]

/** Represents a jump if overflow instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJo(l: String)(override val pos: Pos)
    extends DeJump(l)
    with DeIgnore

/** Parser bridge for DeJo.
  */
object DeJo extends ParserBridgePos1[String, DeJo]

/** Represents a jump if greater instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJg(l: String)(override val pos: Pos) extends DeJump(l)

/** Parser bridge for DeJg.
  */
object DeJg extends ParserBridgePos1[String, DeJg]

/** Represents a jump if less instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJl(l: String)(override val pos: Pos) extends DeJump(l)

/** Parser bridge for DeJl.
  */
object DeJl extends ParserBridgePos1[String, DeJl]

/** Represents a jump if above instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJa(l: String)(override val pos: Pos) extends DeJump(l)

/** Parser bridge for DeJa.
  */
object DeJa extends ParserBridgePos1[String, DeJa]

/** Represents a jump if below instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJb(l: String)(override val pos: Pos) extends DeJump(l)

/** Parser bridge for DeJb.
  */
object DeJb extends ParserBridgePos1[String, DeJb]

/** Represents a jump if equal instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJe(l: String)(override val pos: Pos) extends DeJump(l)

/** Parser bridge for DeJe.
  */
object DeJe extends ParserBridgePos1[String, DeJe]

/** Represents a jump if not equal instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJne(l: String)(override val pos: Pos) extends DeJump(l)

/** Parser bridge for DeJne.
  */
object DeJne extends ParserBridgePos1[String, DeJne]

/** Represents a jump if greater or equal instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJge(l: String)(override val pos: Pos) extends DeJump(l)

/** Parser bridge for DeJge.
  */
object DeJge extends ParserBridgePos1[String, DeJge]

/** Represents a jump if less or equal instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeJle(l: String)(override val pos: Pos) extends DeJump(l)

/** Parser bridge for DeJle.
  */
object DeJle extends ParserBridgePos1[String, DeJle]

/*
 * ╔══════════════════════════════════════╗
 * ║                                      ║
 * ║                Flags                 ║
 * ║                                      ║
 * ╚══════════════════════════════════════╝
 */

/** Represents a flag setting instruction.
  * @param dst
  *   the destination operand
  */
sealed trait Flag(val dst: DeDst) extends DeInstr {
  override def dsts: Set[DeDst] = Set(dst)
}

/** Represents a set if equal instruction.
  * @param d
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class DeSete(d: DeDst)(override val pos: Pos) extends Flag(d)

/** Parser bridge for DeSete.
  */
object DeSete extends ParserBridgePos1[DeDst, DeSete]

/** Represents a set if not equal instruction.
  * @param d
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class DeSetne(d: DeDst)(override val pos: Pos) extends Flag(d)

/** Parser bridge for DeSetne.
  */
object DeSetne extends ParserBridgePos1[DeDst, DeSetne]

/** Represents a set if less instruction.
  * @param d
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class DeSetl(d: DeDst)(override val pos: Pos) extends Flag(d)

/** Parser bridge for DeSetl.
  */
object DeSetl extends ParserBridgePos1[DeDst, DeSetl]

/** Represents a set if greater or equal instruction.
  * @param d
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class DeSetge(d: DeDst)(override val pos: Pos) extends Flag(d)

/** Parser bridge for DeSetge.
  */
object DeSetge extends ParserBridgePos1[DeDst, DeSetge]

/** Represents a set if greater instruction.
  * @param d
  *   the destination operand
  * @param pos
  *   the position in the source code
  */

case class DeSetg(d: DeDst)(override val pos: Pos) extends Flag(d)

/** Parser bridge for DeSetg.
  */
object DeSetg extends ParserBridgePos1[DeDst, DeSetg]

/** Represents a set if less or equal instruction.
  * @param d
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class DeSetle(d: DeDst)(override val pos: Pos) extends Flag(d)

/** Parser bridge for DeSetle.
  */
object DeSetle extends ParserBridgePos1[DeDst, DeSetle]

/** Represents a set if zero instruction.
  * @param d
  *   the destination operand
  * @param pos
  *   the position in the source code
  */
case class DeSetz(d: DeDst)(override val pos: Pos) extends Flag(d)

/** Parser bridge for DeSetz.
  */
object DeSetz extends ParserBridgePos1[DeDst, DeSetz]

/*
 * ╔══════════════════════════════════════╗
 * ║                                      ║
 * ║              Conversion              ║
 * ║                                      ║
 * ╚══════════════════════════════════════╝
 */

/** Represents a conversion instruction.
  * @param pos
  *   the position in the source code
  */
case class DeConv(override val pos: Pos) extends DeInstr with DeIgnore

/** Parser bridge for DeConv.
  */
object DeConv extends ParserBridgePos0[DeConv]

/*
 * ╔══════════════════════════════════════╗
 * ║                                      ║
 * ║            Function Calls            ║
 * ║                                      ║
 * ╚══════════════════════════════════════╝
 */

/** Represents a call instruction.
  * @param l
  *   the target label
  * @param pos
  *   the position in the source code
  */
case class DeCall(l: String)(override val pos: Pos) extends DeInstr {
  override def dsts: Set[DeDst] = Set(DeReg("rax"))
}

/** Parser bridge for DeCall.
  */
object DeCall extends ParserBridgePos1[String, DeCall]

/** Represents a return instruction.
  * @param pos
  *   the position in the source code
  */
case class DeRet(override val pos: Pos) extends DeInstr with DeIgnore {
  override def srcs: Set[DeOperand] = Set(DeReg("rax"))
}

/** Parser bridge for DeRet.
  */
object DeRet extends ParserBridgePos0[DeRet]
