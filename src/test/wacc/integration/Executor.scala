package test.wacc.integration

import scala.sys.process._
import scala.concurrent.duration._
import scala.concurrent.Future
import scala.concurrent.Await
import scala.concurrent.ExecutionContext

import java.io.ByteArrayInputStream
import java.io.File

import wacc.writeToFile
import wacc.destinationFile

case class RunResult(
    result: Boolean,
    output: String,
    exitCode: Int
)

def waccExec(path: String, input: String, data: CompilationData): RunResult = {
  val saved = writeToFile(destinationFile(path), input)
  val asm = saved.replace(".s", "")
  val osName = System.getProperty("os.name").toLowerCase
  val compileCmd = if (osName.contains("win")) {
    Process(s"gcc -o $asm $saved")
  } else {
    Process(s"gcc -o $asm -z noexecstack $saved")
  }
  val exitCode = compileCmd.!

  if (exitCode != 0) {
    RunResult(false, "", exitCode)
  } else {
    val asmFile = new File(asm)
    val maxWait = 5.seconds
    val startTime = System.nanoTime()
    while (
      !asmFile.exists() &&
      System.nanoTime() - startTime < maxWait.toNanos
    ) {
      Thread.sleep(100)
    }

    if (!asmFile.exists()) {
      return RunResult(false, s"$asm not created after $maxWait", -1)
    }

    val fileType = Process(s"file $asm").!!.trim
    if (!fileType.contains("ELF") && !fileType.contains("executable")) {
      return RunResult(false, s"$asm is not an executable: $fileType", -1)
    }

    implicit val ec: ExecutionContext = ExecutionContext.global

    val (output, processExitCode) =
      try {
        val outputBuffer = new StringBuilder
        val processLogger = ProcessLogger(
          (o: String) => outputBuffer.append(o + "\n"),
          (e: String) => outputBuffer.append(e + "\n")
        )

        val process = data.input match {
          case Some(inputData) =>
            val formattedInput = inputData.split(" ").mkString("\n")
            Process(s"./$asm").#<(
              new ByteArrayInputStream(formattedInput.getBytes)
            )
          case None =>
            Process(s"./$asm")
        }

        val futureExitCode: Future[Int] = Future {
          process ! (processLogger)
        }

        val exitCode = try {
          Await.result(futureExitCode, 1.second)
        } catch {
          case _: java.util.concurrent.TimeoutException =>
            -1
        }

        (outputBuffer.toString.trim, exitCode)
      } finally {
        new File(saved).delete()
        asmFile.delete()
      }

    RunResult(true, output, processExitCode)
  }
}
