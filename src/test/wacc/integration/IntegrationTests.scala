package test.wacc.integration

import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec

import test.wacc.TestParser

import parsley.{Success, Failure}

class SyntaxIntegrationTests extends IntegrationTests("syntax")
class SemanticIntegrationTests extends IntegrationTests("semantic")
class CodegenIntegrationTests extends IntegrationTests("codegen")

abstract class IntegrationTests(private val name: String) extends AnyFlatSpec with Matchers {
    
    TestParser.foreach(name) { (scope, test) =>
        it should s"${scope.should} for ${test}" in {
            (wacc.compile(s"test_integration/$test") match {
                case Success(x) => 0
                case Failure(x) => 
                    println(x.map(_.toString).mkString("\n"))
                    x(0).code
            }) shouldEqual scope.expected
        }
    }
}