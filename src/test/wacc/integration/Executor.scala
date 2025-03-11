package test.wacc.integration

import scala.sys.process._
import scala.concurrent.duration._
import scala.concurrent.Future
import scala.concurrent.Await
import scala.concurrent.ExecutionContext
import java.io.File

import wacc.writeToFile
import wacc.destinationFile

case class RunResult(
    result: Boolean,
    output: String,
    exitCode: Int
)

def waccExec(path: String, input: String, data: CompilationData): RunResult = {
  val saved = writeToFile(destinationFile(path, ".s"), input)
  val asm = saved.replace(".s", "")
  val osName = System.getProperty("os.name").toLowerCase

  val compileCmd = if (osName.contains("win")) {
    Process(s"gcc -o $asm $saved")
  } else {
    Process(s"gcc -o $asm -z noexecstack $saved")
  }

  val exitCode = compileCmd.!

  if (exitCode != 0) {
    return RunResult(false, "", exitCode)
  }

  val asmFile = new File(asm)
  val maxWait = 5.seconds
  val startTime = System.nanoTime()

  while (!asmFile.exists() && System.nanoTime() - startTime < maxWait.toNanos) {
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

  val outputBuffer = new StringBuilder
  val errorBuffer = new StringBuilder
  var processExitCode = -1

  val processIO = new ProcessIO(
    in => {
      // Send input to the process if required
      data.input.foreach { inputData =>
        in.write(inputData.getBytes)
        in.close()
      }
    },
    out => {
      // Read standard output
      scala.io.Source
        .fromInputStream(out)
        .getLines()
        .foreach(outputBuffer.append(_).append("\n"))
      out.close()
    },
    err => {
      // Read standard error
      scala.io.Source
        .fromInputStream(err)
        .getLines()
        .foreach(errorBuffer.append(_).append("\n"))
      err.close()
    }
  )

  val process = Process(s"./$asm").run(processIO)

  val futureExitCode: Future[Int] = Future {
    processExitCode = process.exitValue()
    processExitCode
  }

  try {
    Await.result(futureExitCode, 3.seconds) // Increased timeout to 3 seconds
  } catch {
    case _: java.util.concurrent.TimeoutException =>
      process.destroy()
      return RunResult(false, "Execution timed out", -1)
  } finally {
    new File(saved).delete()
    asmFile.delete()
  }

  RunResult(
    true,
    outputBuffer.toString.trim + errorBuffer.toString.trim,
    processExitCode
  )
}
