package test.wacc.integration

import test.wacc.util.IgnorerFlatSpec
import test.wacc.TestParser
import scala.io.Source
import parsley.Success
import parsley.Failure
import parsley.Result
import wacc.error.WaccError

case class CompilationData(
    input: Option[String],
    output: Option[String],
    exitCode: Option[String]
)

type CompilationFunc = (String, Int) => Result[List[WaccError], String]

class CompilationTests() extends AbstractCompilationTests(wacc.compile)

abstract class AbstractCompilationTests(comp: CompilationFunc) extends IgnorerFlatSpec {
  def extract(filename: String): CompilationData = {
    val fileContents = Source.fromFile(filename).getLines().toList

    // Split files by empty lines
    val split = fileContents
      .foldRight(List(List[String]()))((line, acc) =>
        if (line.isEmpty) {
          List() :: acc
        } else {
          (line :: acc.head) :: acc.tail
        }
      )
      .map(_.map(_.replace("#Input", "# Input")))

      // Remove lines without a #
      .map(_.filter(_.startsWith("# ")).map(_.substring(2)).mkString("\n"))

    val input = split.find(_.startsWith("Input:")).map(_.substring(6).trim)
    val output = split.find(_.startsWith("Output:")).map(_.substring(7).trim)
    val exitCode = split.find(_.startsWith("Exit:")).map(_.substring(5).trim)

    CompilationData(input, output, exitCode)
  }

  def shouldCodeMatch(actual: String, expected: String): Unit = {
    val hexPattern = "0x[0-9a-fA-F]*".r
    val normalizedActual = hexPattern
      .replaceAllIn(actual, "#addrs#")
      .linesIterator
      .map {
        case line if line.startsWith("fatal error") => "#runtime_error#"
        case line                                   => line.trim
      }
      .mkString("\n")
    val normalizedExpected = expected.split("\n").map(_.trim).mkString("\n")
    normalizedActual shouldEqual normalizedExpected
  }

  TestParser.foreach("codegen") { (scope, test, ignored) =>
    if (ignored) {
      ignore should s"compile for ${test}" in {
        assume(!ignored, "Test is ignored")
      }
      ignore should s"assemble for ${test}" in {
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
          comp(s"test_integration/$test", Int.MaxValue)
        } catch {
          case x =>
            println("ERROR:")
            println(x.toString())
            println(x.printStackTrace())
            println("------")
            Failure(List())
        }

      it should s"compile for ${test}" in {
        compiled match {
          case Success(x) => 0
          case Failure(x) =>
            if (scope.expected == 0)
              println(x.map(_.asStr).mkString("\n\n"))
            -1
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
                shouldCodeMatch(exec.output, output)
              }
            }
          }

          data.exitCode.foreach { code =>
            it should s"give correct exit code for ${test}" in {
              exec.exitCode shouldEqual code.toInt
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
