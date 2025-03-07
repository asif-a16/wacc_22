package wacc.decompiler.backend.cfa

import wacc.decompiler.frontend._

sealed abstract class CFAItem(val is: Seq[DeInstr])

case class CFABlock(i: Seq[DeInstr]) extends CFAItem(i)

case class CFALoop(i: Seq[DeInstr]) extends CFAItem(i)

case class CFAIfThenElse(i: Seq[DeInstr]) extends CFAItem(i)

case class CFAFunction(val name: String, val cfg: CFG, val items: Seq[CFAItem])

def extractFuncData(instrs: Seq[DeInstr]): Unit = {
  val name = instrs.head.asInstanceOf[DeLabel].name

  println(s"Function: $name")

  val cfg = buildCFG(instrs, ignoreUnlinked = true)

  // println("Control Flow Graph:")
  // cfg.blocks.foreach { case (id, block) =>
  //   println(s"Block $id:")
  //   block.instructions.foreach(println)
  //   println()
  // }

  val dominators = cfg.computeDominators()

  val loops: Set[Set[Int]] = cfg.findLoops(dominators, _.isInstanceOf[DeCall])

  // Print detected loops
  println("Detected Loops:")
  // TODO: Investigate this order
  loops.foreach(loop => loop.flatMap(cfg.blocks(_).instructions).map(println))

  val controlDependencies: Set[(Int, Int, Int)] = cfg.detectIfThenElse()

  // Print control dependence relationships
  println("Control Dependencies:")
  controlDependencies.foreach { case (a, b, c) =>
    println(s"Block $a controls: ${(b, c)}")
  }

  println()
}

def cfa(instrs: Seq[DeInstr]): Unit = {
  val funcs = splitFuncs(instrs)
  funcs.foreach(extractFuncData)
}
