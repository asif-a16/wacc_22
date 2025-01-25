package test.wacc.integration.yml

import io.circe.{ParsingFailure, Json, Error, yaml}
import io.circe.generic.auto.*
import java.io.FileReader
import scala.util.Try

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
}