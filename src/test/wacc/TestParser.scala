package test.wacc

import scala.util.Try
import java.io.FileReader

import io.circe.{ParsingFailure, Json, Error, yaml}
import io.circe.generic.auto.*

object TestParser {

  /** Represents the configuration for the tests.
    * @param scopes
    *   The list of test scopes.
    */
  case class TestConfig(scopes: List[TestScope])

  /** Represents a test scope.
    * @param name
    *   The name of the scope.
    * @param expected
    *   The expected result.
    * @param should
    *   The description of the test.
    * @param suites
    *   The list of test suites.
    */
  case class TestScope(
      name: String,
      expected: Int,
      should: String,
      suites: List[TestSuite]
  )

  /** Represents a test suite.
    * @param name
    *   The name of the suite.
    * @param tests
    *   The list of tests.
    */
  case class TestSuite(name: String, tests: List[String])

  /** Processes the JSON configuration.
    * @param json
    *   The JSON configuration.
    * @return
    *   The parsed test configuration.
    */
  def processJson(
      json: Either[ParsingFailure, Json]
  ): Either[Error, TestConfig] = json.flatMap(_.as[TestConfig])

  /** Reads the test configuration file.
    */
  val testFile: Either[Throwable, FileReader] = Try {
    new FileReader("src/test/resources/tests.yml")
  }.toEither

  /** Parses the test configuration.
    */
  val testConfig: Either[Throwable, TestConfig] =
    testFile.flatMap(f => processJson(yaml.parser.parse(f)))

  /** Retrieves the test scopes for the given name.
    * @param name
    *   The name of the test suite.
    * @return
    *   The list of test scopes.
    */
  private def scopes(name: String) = TestParser.testConfig match {
    case Right(value) => value.scopes.filter(_.name == name)
    case Left(value)  => Nil
  }

  /** Iterates over the test scopes and applies the given function.
    * @param name
    *   The name of the test suite.
    * @param f
    *   The function to apply.
    */
  def foreach(name: String)(f: (TestScope, String, Boolean) => Unit) =
    scopes(name).foreach { scope =>
      scope.suites.foreach { suite => suite.tests.foreach(test =>
        f(scope, test, test.head == ';')
      ) }
    }
}
