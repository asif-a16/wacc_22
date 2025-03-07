package wacc.decompiler.backend

import wacc.decompiler.frontend.DeInstr

def decodegen(instrs: Seq[DeInstr]): Unit = {

  instrs.foreach(println)
  println()

  val cfg = buildCFG(instrs, ignoreUnlinked = true)
  
  for ((id, block) <- cfg.blocks) {
    println(s"Block $id:")
    for (instr <- block.instructions) {
      println(s"  $instr")
    }
    println()
  }
}