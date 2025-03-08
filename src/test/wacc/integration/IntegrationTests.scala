package test.wacc.integration

import test.wacc.TestParser

import parsley.{Success, Failure}
import test.wacc.util.IgnorerFlatSpec

/** Integration tests for syntax analysis.
  */
class SyntaxIntegrationTests extends IntegrationTests("syntax")

/** Integration tests for semantic analysis.
  */
class SemanticIntegrationTests extends IntegrationTests("semantic")

/** Integration tests for code generation.
  */
class CodegenIntegrationTests extends IntegrationTests("codegen")

/** Base class for integration tests.
  * @param name
  *   The name of the test suite.
  */
abstract class IntegrationTests(private val name: String)
    extends IgnorerFlatSpec {

  TestParser.foreach(name) { (scope, test, ignored) =>
    itOrIgnore(
      ignored,
      s"${scope.should} for ${test}", {
        assume(!ignored, "Test is ignored")

        if (pendingTests.contains(test)) {
          pending
        }

        (wacc.compile(s"test_integration/$test", Int.MaxValue) match {
          case Success(x) => 0
          case Failure(x) =>
            if (scope.expected == 0)
              println(x.map(_.asStr).mkString("\n\n"))
            x(0).code
        }) shouldEqual scope.expected
      }
    )
  }
}
