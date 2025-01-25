package wacc

import org.scalatest.matchers.should.Matchers
import org.scalatest.AppendedClues.convertToClueful

import java.nio.file.{Files, Paths}
import test.wacc.integration.yml.TestParser
import test.wacc.integration.yml.TestParser.TestScope
import org.scalatest.flatspec.AnyFlatSpec

class IntegrationTests extends AnyFlatSpec with Matchers {

    "An example test" should "run properly" in {
        val result = 2 + 2
        result should be(4)
    }

    "codegen" should "parse" in {
        val path = Paths.get("test_integration/")
        Files.isDirectory(path) shouldBe true withClue s"$path is not a directory."

        val scopes: List[TestScope] = TestParser.testConfig match {
            case Right(value) => value.scopes
            case Left(value) => fail(value)
        }
        scopes(2).name shouldBe "codegen" withClue s"First scope should be codegen."

        val suites = scopes(2).suites

        suites.foreach {suite =>
            suite.tests.foreach {test =>
                wacc.compile(s"test_integration/$test") shouldBe 0 withClue s"Failed to compile ${test}."
            }    
        }
    }
}