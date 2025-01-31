package test.wacc

import scala.util.Try
import java.io.FileReader

import io.circe.{ParsingFailure, Json, Error, yaml}
import io.circe.generic.auto.*

object TestParser {
    case class TestConfig(scopes: List[TestScope])
    case class TestScope(name: String, expected: Int, should: String, suites: List[TestSuite])
    case class TestSuite(name: String, tests: List[String])

    def processJson(
        json: Either[ParsingFailure, Json]
    ): Either[Error, TestConfig] = json.flatMap(_.as[TestConfig])

    val testFile: Either[Throwable, FileReader] = Try {
        new FileReader("src/test/resources/tests.yml")
    }.toEither

    val testConfig: Either[Throwable, TestConfig] = 
        testFile.flatMap(f => processJson(yaml.parser.parse(f)))

    private def scopes(name: String) = TestParser.testConfig match {
        case Right(value) => value.scopes.filter(_.name == name)
        case Left(value) => Nil
    }

    def foreach(name: String)(f: (TestScope, String) => Unit) = scopes(name).foreach { scope =>
        scope.suites.foreach { suite => suite.tests.foreach(f(scope, _)) }
    }
}