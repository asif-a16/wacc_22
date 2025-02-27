package test.wacc.integration

import scala.sys.process._
import scala.concurrent.duration._
import wacc.writeToFile
import wacc.destinationFile
import java.io.ByteArrayInputStream
import java.io.File
import scala.concurrent.Future
import scala.concurrent.Await
import scala.concurrent.ExecutionContext

case class RunResult(
    result: Boolean,
    output: String,
    exitCode: Int
)

def waccExec(path: String, input: String, data: CompilationData): RunResult = {
  println(path)
  println(input)
  val saved = writeToFile(destinationFile(path), input)
  val asm = saved.replace(".s", "")
  println(saved)

  // --- FIX 1: Run gcc ONCE and capture exit code ---
  val compileCmd = Process(s"gcc -o $asm -z noexecstack $saved")
  val exitCode = compileCmd.! // Execute once and store result
  println(s"GCC exit code: $exitCode")

  if (exitCode != 0) {
    RunResult(false, "", exitCode)
  } else {
    val asmFile = new File(asm)

    // --- NEW: Wait for file to appear ---
    val maxWait = 5.seconds
    val startTime = System.nanoTime()
    while (
      !asmFile.exists() &&
      System.nanoTime() - startTime < maxWait.toNanos
    ) {
      Thread.sleep(100) // Check every 100ms
    }

    if (!asmFile.exists()) {
      return RunResult(false, s"$asm not created after $maxWait", -1)
    }

    // --- NEW: Verify executable format ---
    val fileType = Process(s"file $asm").!!.trim
    if (!fileType.contains("ELF") && !fileType.contains("executable")) {
      return RunResult(false, s"$asm is not an executable: $fileType", -1)
    }

    println(Process(s"ls").!!)

    // --- NEW: Debug with absolute path ---
    println(s"Attempting to execute: ${asmFile.getAbsolutePath}")

    // --- FIX 4: Use absolute path to execute ---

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

        try {
          Await.result(futureExitCode, 1.second)
        } catch {
          case _: java.util.concurrent.TimeoutException =>
            -1 // Return -1 for timeout
        }

        (outputBuffer.toString.trim, exitCode)
      } finally {
        // --- DELAYED CLEANUP: Delete files AFTER execution ---
        new File(saved).delete()
        asmFile.delete()
      }

    RunResult(true, output, processExitCode)
  }
}
