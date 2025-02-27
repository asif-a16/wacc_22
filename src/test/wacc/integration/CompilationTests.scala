package test.wacc.integration

import test.wacc.util.IgnorerFlatSpec
import test.wacc.TestParser
import scala.io.Source
import scala.util.matching.Regex
import parsley.Success
import parsley.Failure

case class CompilationData(
    input: Option[String],
    output: Option[String],
    exitCode: Option[String]
)

class CompilationTests extends IgnorerFlatSpec {
  def extract(filename: String): CompilationData = {
    val fileContents = Source.fromFile(filename).getLines().toList

    val inputPattern: Regex = "# Input:(.*)".r
    val outputPattern: Regex = "# Output:(.*)".r
    val exitPattern: Regex = "# Exit:(.*)".r

    val input = fileContents
      .collectFirst { case inputPattern(value) => Some(value.trim) }
      .getOrElse(None)
    val output = fileContents
      .collectFirst { case outputPattern(value) => Some(value.trim) }
      .getOrElse(None)
    val exitCode = fileContents
      .collectFirst { case exitPattern(value) => Some(value.trim) }
      .getOrElse(None)

    CompilationData(input, output, exitCode)
  }

  TestParser.foreach("codegen") { (scope, test, ignored) =>
    if (ignored) {
      ignore should s"compile for ${test}" in {
        assume(!ignored, "Test is ignored")
      }
      ignore should s"give correct output for ${test}" in {
        assume(!ignored, "Test is ignored")
      }
      ignore should s"give correct exit code for ${test}" in {
        assume(!ignored, "Test is ignored")
      }
    } else {

      val data = extract(s"test_integration/$test")

      val compiled =
        try {
          wacc.compile(s"test_integration/$test")
        } catch {
          case _ => Failure(List())
        }

      it should s"compile for ${test}" in {
        compiled match {
          case Success(x) => 0
          case Failure(x) =>
            if (scope.expected == 0)
              println(x.map(_.asStr).mkString("\n\n"))
            x(0).code
        } shouldEqual scope.expected
      }

      compiled match {
        case Success(x) => {
          val exec = waccExec(test, x, data)

          it should s"assemble for ${test}" in {
            exec.result shouldEqual true
          }

          data.output.foreach { output =>
            it should s"give correct output for ${test}" in {
              if (
                exec.output.count(_ == '\n') > 50 && !exec.output.equals(output)
              ) {
                fail("Output too long")
              } else {
                exec.output shouldEqual output
              }
            }
          }

          data.exitCode.foreach { code =>
            it should s"give correct exit code for ${test}" in {
              exec.result shouldEqual code
            }
          }
        }
        case Failure(_) => {
          it should s"assemble for ${test}" in {
            fail("Compilation failed")
          }
          it should s"give correct output for ${test}" in {
            fail("Compilation failed")
          }
          it should s"give correct exit code for ${test}" in {
            fail("Compilation failed")
          }
        }
      }
    }
  }
}
