package test.wacc.unit.codegen

import org.scalatest.matchers.{MatchResult, Matcher}
import wacc.backend.Instr
import wacc.backend.Instr._
import wacc.backend.GenericReg
import wacc.backend.GenericReg._
import wacc.backend.Operand

/** Custom matchers for instruction sequences.
  */
object CustomMatchers {

  /** Matcher for sequences of instructions.
    *
    * @param expected
    *   The expected sequence of instructions.
    */
  class InstrSeqMatcher(expected: Seq[Instr[GenericReg]])
      extends Matcher[Seq[Instr[GenericReg]]] {
    def apply(left: Seq[Instr[GenericReg]]): MatchResult = {
      val regMap = scala.collection.mutable.Map[Int, Int]()
      val labelMap = scala.collection.mutable.Map[String, String]()

      /** Matches registers, allowing for remapping.
        *
        * @param leftReg
        *   The left operand.
        * @param rightReg
        *   The right operand.
        * @return
        *   True if the registers match, false otherwise.
        */
      def matchRegs(leftReg: Operand[?], rightReg: Operand[?]): Boolean =
        (leftReg, rightReg) match {
          case (Generic(id1), Generic(id2)) => {
            (regMap.get(id1), regMap.get(id2)) match {
              case (Some(l), Some(r)) => l == id2 && r == id1
              case (None, None) =>
                regMap += (id1 -> id2)
                regMap += (id2 -> id1)
                true
              case _ => false
            }
          }
          case _ => leftReg == rightReg
        }

      def matchLabels(
          left: String | Label[?] | Either[String, Label[?]],
          right: String | Label[?] | Either[String, Label[?]]
      ): Boolean = {
        val l = left match {
          case Label(x)        => x
          case x: Either[?, ?] => x.map(_.name).merge
          case x: String       => x
        }
        val r = right match {
          case Label(x)        => x
          case x: Either[?, ?] => x.map(_.name).merge
          case x: String       => x
        }
        _matchLabels(l, r)
      }

      def _matchLabels(leftLabel: String, rightLabel: String): Boolean = {
        (labelMap.get(leftLabel), labelMap.get(rightLabel)) match {
          case (Some(l), Some(r)) => l == rightLabel && r == leftLabel
          case (None, None) =>
            labelMap += (leftLabel -> rightLabel)
            labelMap += (rightLabel -> leftLabel)
            true
          case _ => false
        }
      }

      val matched = left.zip(expected).forall {
        case (Mov(x1, y1), Mov(x2, y2)) =>
          matchRegs(x1, x2) && matchRegs(y1, y2)
        case (Not(x1), Not(x2)) => matchRegs(x1, x2)
        case (Neg(x1), Neg(x2)) => matchRegs(x1, x2)
        case (Add(x1, y1), Add(x2, y2)) =>
          matchRegs(x1, x2) && matchRegs(y1, y2)
        case (Sub(x1, y1), Sub(x2, y2)) =>
          matchRegs(x1, x2) && matchRegs(y1, y2)
        case (IMul(x1, Some(y1)), IMul(x2, Some(y2))) =>
          matchRegs(x1, x2) && matchRegs(y1, y2)
        case (Div(x1), Div(x2)) => matchRegs(x1, x2)
        case (Cmp(x1, y1), Cmp(x2, y2)) =>
          matchRegs(x1, x2) && matchRegs(y1, y2)
        case (Jg(l1), Jg(l2))   => matchLabels(l1, l2)
        case (Jz(l1), Jz(l2))   => matchLabels(l1, l2)
        case (Jl(l1), Jl(l2))   => matchLabels(l1, l2)
        case (Jnz(l1), Jnz(l2)) => matchLabels(l1, l2)
        case (Jmp(l1), Jmp(l2)) => matchLabels(l1, l2)
        case (And(x1, y1), And(x2, y2)) =>
          matchRegs(x1, x2) && matchRegs(y1, y2)
        case (Or(x1, y1), Or(x2, y2)) =>
          matchRegs(x1, x2) && matchRegs(y1, y2)
        case (Push(x1), Push(x2))   => matchRegs(x1, x2)
        case (Pop(x1), Pop(x2))     => matchRegs(x1, x2)
        case (Call(l1), Call(l2))   => matchLabels(l1, l2)
        case (Label(l1), Label(l2)) => matchLabels(l1, l2)
        case (a, b)                 =>
          println(s"$a did not equal $b")
          false
      }

      MatchResult(
        matched,
        s"Sequences did not match: $left did not equal $expected",
        s"Sequences matched: $left equaled $expected"
      )
    }
  }

  /** Creates a matcher for instruction sequences.
    *
    * @param expected
    *   The expected sequence of instructions.
    * @return
    *   An InstrSeqMatcher for the expected sequence.
    */
  def matchInstrSeq(expected: Seq[Instr[GenericReg]]): InstrSeqMatcher =
    new InstrSeqMatcher(expected)
}
