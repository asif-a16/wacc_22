package test.wacc.integration

import org.scalatest.matchers.should.Matchers
import org.scalatest.AppendedClues.convertToClueful

import java.nio.file.{Files, Paths}
import test.wacc.integration.yml.TestParser
import test.wacc.integration.yml.TestParser.TestScope
import org.scalatest.flatspec.AnyFlatSpec

class SyntaxTests extends IntegrationTests("syntax")
class SemanticTests extends IntegrationTests("semantic")
class CodeGenTests extends IntegrationTests("codegen")

abstract class IntegrationTests(val scope: String) extends AnyFlatSpec with Matchers {

    val path = Paths.get("test_integration/")
    Files.isDirectory(path) shouldBe true withClue s"$path is not a directory."

    val scopes: List[TestScope] = TestParser.testConfig match {
        case Right(value) => value.scopes
        case Left(value) => fail(value)
    }
    scopes.filter(_.name == scope).foreach { scope =>
        scope.suites.foreach {suite =>
            suite.tests.foreach {test =>
                it should s"${scope.name} ${test}" in {
                    wacc.compile(s"test_integration/$test") shouldBe scope.expected withClue s"Failed to compile ${test}."
                }
            }    
        }
    }
}