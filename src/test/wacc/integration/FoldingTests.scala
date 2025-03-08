package wacc.integration

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import wacc.backend.optimisation.Constants.fold
import wacc.analysis
import wacc.util._

import java.io.File

class FoldingIntegrationTests extends AnyFlatSpec with Matchers {
  
  val beforeDir = File("src/test/resources/folding/before")
  val afterDir = File("src/test/resources/folding/after")
  
  // List all files in the before directory
  val beforeFiles = Option(beforeDir.listFiles).getOrElse(Array.empty[File])
    .filter(_.getName.endsWith(".wacc"))
    
  // For each file in the before directory
  beforeFiles.foreach { beforeFile =>
    val filename = beforeFile.getName
    val afterFile = File(afterDir, filename)
    
    s"Folding transformation for $filename" should "produce the expected AST" in {
      // Parse the before file and apply folding
      val beforeAST = (analysis ->> fold)(beforeFile.getPath())

      if (afterFile.exists()) {        
        // Parse the after file
        val afterAST = analysis(afterFile.getPath())

        if (beforeAST.isFailure) fail()

        // Assert that both parses were successful
        beforeAST.isSuccess shouldBe true
        afterAST.isSuccess shouldBe true
        
        // Compare the entire AST, not just statements
        beforeAST.get shouldEqual afterAST.get
      } else {
        // We expect some kind of error
        beforeAST.isFailure shouldBe true
      }
    }
  }
}