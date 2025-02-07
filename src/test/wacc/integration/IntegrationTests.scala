package test.wacc.integration

import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec

import test.wacc.TestParser

import parsley.{Success, Failure}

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
    extends AnyFlatSpec
    with Matchers {

  TestParser.foreach(name) { (scope, test) =>
    it should s"${scope.should} for ${test}" in {
      (wacc.compile(s"test_integration/$test") match {
        case Success(x) => 0
        case Failure(x) =>
          if (scope.expected == 0)
            println(x.map(_.asStr).mkString("\n\n"))
          x(0).code
      }) shouldEqual scope.expected
    }
  }
}
