package test.wacc.integration

import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.AppendedClues

import test.wacc.integration.TestParser.TestScope

import parsley.{Success, Failure}

class SyntaxIntegrationTests extends IntegrationTests("syntax")
class SemanticIntegrationTests extends IntegrationTests("semantic")
class CodegenIntegrationTests extends IntegrationTests("codegen")

abstract class IntegrationTests(val scope: String) extends AnyFlatSpec
    with Matchers with AppendedClues {

    val scopes: List[TestScope] = TestParser.testConfig match {
        case Right(value) => value.scopes
        case Left(value) => fail(value)
    }
    
    scopes.filter(_.name == scope).foreach { scope =>
        scope.suites.foreach {suite =>
            suite.tests.foreach {test =>
                it should s"${scope.should} for ${test}" in {
                    val res = wacc.compile(s"test_integration/$test")
                    res should matchPattern {
                        case (scope.expected, _) =>
                    } withClue (res._2 match {
                        case Success(x) => s"\n${x}\n"
                        case Failure(x) => s"\n${x}\n"
                    })
                }
            }    
        }
    }
}