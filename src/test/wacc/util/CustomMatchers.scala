package test.wacc.util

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
          case (Generic(id1, _), Generic(id2, _)) => {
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

      /** Matches two labels to determine if they are equivalent.
        *
        * @param left
        *   The first label to match. It can be a String, a Label, or an Either
        *   containing a String or a Label.
        * @param right
        *   The second label to match. It can be a String, a Label, or an Either
        *   containing a String or a Label.
        * @return
        *   A Boolean indicating whether the two labels match.
        */
      def matchLabels(
          left: String | Label[?] | Either[String, Label[?]],
          right: String | Label[?] | Either[String, Label[?]]
      ): Boolean = {
        val l = left match {
          case x: Label[?]                 => x.n
          case x: Either[String, Label[?]] => x.map(_.n).merge
          case x: String                   => x
        }
        val r = right match {
          case x: Label[?]                 => x.n
          case x: Either[String, Label[?]] => x.map(_.n).merge
          case x: String                   => x
        }
        _matchLabels(l, r)
      }

      /** Matches two labels by checking if they are mapped to each other in the
        * labelMap. If both labels are not present in the map, they are added as
        * a pair.
        *
        * @param leftLabel
        *   the first label to match
        * @param rightLabel
        *   the second label to match
        * @return
        *   true if the labels match or are successfully added to the map, false
        *   otherwise
        */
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
        case (Mov(x1, y1, _), Mov(x2, y2, _)) =>
          matchRegs(x1, x2) && matchRegs(y1, y2)
        case (Not(x1), Not(x2)) => matchRegs(x1, x2)
        case (Neg(x1), Neg(x2)) => matchRegs(x1, x2)
        case (Add(x1, y1, _), Add(x2, y2, _)) =>
          matchRegs(x1, x2) && matchRegs(y1, y2)
        case (Sub(x1, y1), Sub(x2, y2)) =>
          matchRegs(x1, x2) && matchRegs(y1, y2)
        case (IMul(x1, y1, _), IMul(x2, y2, _)) =>
          matchRegs(x1, x2) && matchRegs(y1, y2)
        case (IDiv(x1, _), IDiv(x2, _)) => matchRegs(x1, x2)
        case (Cmp(x1, y1), Cmp(x2, y2)) =>
          matchRegs(x1, x2) && matchRegs(y1, y2)
        case (Xor(x1, y1), Xor(x2, y2)) =>
          matchRegs(x1, x2) && matchRegs(y1, y2)
        case (Jg(l1), Jg(l2))     => matchLabels(l1, l2)
        case (Jz(l1), Jz(l2))     => matchLabels(l1, l2)
        case (Jl(l1), Jl(l2))     => matchLabels(l1, l2)
        case (Jnz(l1), Jnz(l2))   => matchLabels(l1, l2)
        case (Je(l1), Je(l2))     => matchLabels(l1, l2)
        case (Jne(l1), Jne(l2))   => matchLabels(l1, l2)
        case (Jmp(l1), Jmp(l2))   => matchLabels(l1, l2)
        case (Sete(x1), Sete(x2)) => matchRegs(x1, x2)
        case (Setz(x1), Setz(x2)) => matchRegs(x1, x2)
        case (Conv(x1), Conv(x2)) => matchRegs(x1, x2)
        case (And(x1, y1), And(x2, y2)) =>
          matchRegs(x1, x2) && matchRegs(y1, y2)
        case (Or(x1, y1), Or(x2, y2)) =>
          matchRegs(x1, x2) && matchRegs(y1, y2)
        case (Push(x1), Push(x2))       => matchRegs(x1, x2)
        case (Pop(x1), Pop(x2))         => matchRegs(x1, x2)
        case (Call(l1, _), Call(l2, _)) => matchLabels(l1, l2)
        case (l1: Label[GenericReg], l2: Label[GenericReg]) =>
          matchLabels(l1, l2)
        case (a, b) =>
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
