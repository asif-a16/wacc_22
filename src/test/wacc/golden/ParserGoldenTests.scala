package test.wacc.golden

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.golden.GoldenMatchers
import org.scalatest.matchers.should.Matchers._

import test.wacc.TestParser
import parsley.Failure

class SyntaxErrorTests extends ParserGoldenTests("syntax")
class SemanticErrorTests extends ParserGoldenTests("semantic")

abstract class ParserGoldenTests(private val name: String)
    extends AnyFlatSpec
    with GoldenMatchers {

  TestParser.foreach(name) { (scope, test) =>
    it should s"error well for ${test}" in {
      wacc.compile(s"test_integration/$test") match {
        case Failure(x) =>
          x.map(_.asStr).mkString("\n\n") should matchGolden(
            s"test_golden/${test}.golden"
          )
        case _ => fail("No error message provided.")
      }
    }
  }
}
