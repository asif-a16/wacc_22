package test.wacc.golden

import org.scalatest.golden.GoldenMatchers

import test.wacc.TestParser
import parsley.Failure
import test.wacc.util.IgnorerFlatSpec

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
    extends IgnorerFlatSpec
    with GoldenMatchers {

  TestParser.foreach(name) { (scope, test, ignored) =>
    itOrIgnore(
      ignored,
      s"error well for ${test}", {
        wacc.compile(s"test_integration/$test") match {
          case Failure(x) =>
            val errorMessage =
              x.map(_.asStr).mkString("\n\n").replaceAll("\r\n", "\n")
            errorMessage should matchGolden(
              s"test_golden/${test}.golden"
            )
          case _ => fail("No error message provided.")
        }
      }
    )
  }
}
