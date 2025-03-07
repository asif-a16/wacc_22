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

  // Utility function to normalize both line endings and trailing newlines.
  private def normalize(s: String): String =
    s.replaceAll("\\r\\n?", "\n").stripSuffix("\n")

  TestParser.foreach(name) { (scope, test, ignored) =>
    itOrIgnore(
      ignored,
      s"error well for ${test}", {
        wacc.compile(s"test_integration/$test", Int.MaxValue) match {
          case Failure(x) =>
            val normalizedOutput = normalize(x.map(_.asStr).mkString("\n\n"))
            normalizedOutput should matchGolden(
              s"test_golden/${test}.golden"
            )
          case _ => fail("No error message provided.")
        }
      }
    )
  }
}
