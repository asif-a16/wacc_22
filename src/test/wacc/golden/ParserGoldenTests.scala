package test.wacc.golden

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.golden.GoldenMatchers
import org.scalatest.matchers.should.Matchers._

import test.wacc.TestParser
import parsley.Failure

/** Golden tests for syntax errors.
  */
class SyntaxErrorTests extends ParserGoldenTests("syntax")

/** Golden tests for semantic errors.
  */
class SemanticErrorTests extends ParserGoldenTests("semantic")

/** Base class for parser golden tests.
  * @param name
  *   The name of the test suite.
  */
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
