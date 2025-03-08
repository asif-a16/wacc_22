package wacc.integration

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import wacc.backend.optimisation.Constants.fold
import wacc.analysis
import wacc.util._

import java.io.File

class FoldingIntegrationTests extends AnyFlatSpec with Matchers {
  
  val beforeDir = new File("src/test/resources/folding/before")
  val afterDir = new File("src/test/resources/folding/after")
  
  // List all files in the before directory
  val beforeFiles = Option(beforeDir.listFiles).getOrElse(Array.empty[File])
    .filter(_.getName.endsWith(".wacc"))
    
  // For each file in the before directory
  beforeFiles.foreach { beforeFile =>
    val filename = beforeFile.getName
    val afterFile = new File(afterDir, filename)
    
    s"Folding transformation for $filename" should "produce the expected AST" in {
      // Make sure the corresponding after file exists
      afterFile.exists() shouldBe true
      
      // Parse the before file and apply folding
      val beforeAST = (analysis ->> fold)(beforeFile.getPath())
      
      // Parse the after file
      val afterAST = analysis(afterFile.getPath())

      if (beforeAST.isFailure) fail()

      // Assert that both parses were successful
      beforeAST.isSuccess shouldBe true
      afterAST.isSuccess shouldBe true
      
      // Compare the entire AST, not just statements
      beforeAST.get shouldEqual afterAST.get
    }
  }
}