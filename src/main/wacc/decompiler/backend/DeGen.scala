package wacc.decompiler.backend

import wacc.decompiler.frontend.DeInstr
import wacc.decompiler.frontend.DeCall

def decodegen(instrs: Seq[DeInstr]): Unit = {
  val cfg = buildCFG(instrs, ignoreUnlinked = true)

  println("Control Flow Graph:")
  cfg.blocks.foreach { case (id, block) =>
    println(s"Block $id:")
    block.instructions.foreach(println)
    println()
  }

  val dominators = cfg.computeDominators()

  val loops: Set[Set[Int]] = cfg.findLoops(dominators, _.isInstanceOf[DeCall])

  // Print detected loops
  println("Detected Loops:")
  loops.foreach(loop => println(s"Loop: ${loop.mkString(", ")}"))

  val controlDependencies: Set[(Int, Int, Int)] = cfg.detectIfThenElse()

  // Print control dependence relationships
  println("Control Dependencies:")
  controlDependencies.foreach { case (a, b, c) =>
    println(s"Block $a controls: ${(b, c)}")
  }
}
