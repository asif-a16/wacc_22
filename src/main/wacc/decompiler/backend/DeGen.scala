package wacc.decompiler.backend

import wacc.decompiler.backend.cfa.cfa
import wacc.decompiler.frontend.DeInstr
import wacc.decompiler.backend.cfa.CFAFunction
import wacc.decompiler.backend.map._
import wacc.decompiler.backend.post.postStmts
import wacc.decompiler.backend.post.optimise

def getInstrs(func: CFAFunction, main: Boolean, consts: Map[String, WaccExpr]): (Type, Seq[WaccStmt]) = {
  given Map[String, WaccExpr] = consts
  val procced = aet.Converter.processFunction(func, consts.keySet, main)
  val stmts = map.mapFunc(procced.toList)
  val (t, stmts2) = typed(stmts, consts.map((x, y) => (x, Type.TNone)))
  (t, postStmts(stmts2))
}
def decodegen(instrs: Seq[DeInstr]): String = {
  val (funcs, consts) = pre.splitFuncs(instrs)
  val (mainfunc, cfafuncs) = cfa(funcs)


  // Phase 1:
  val ss = (cfafuncs :+ mainfunc).map(f => {
    getInstrs(f, false, consts)._2
  }).flatten

  val args = pre.findArgs(ss)


  // Phase 2:
  val fs = cfafuncs.map(f => {
    println()
    val extra = args.getOrElse(f.name, Map())
    val (t, stmts) = getInstrs(f, false, consts ++ extra.map(x => (x._1, x._2._2)))
    Wacc.WFunc(t, f.name, extra.toSeq.map(x => (x._2._1, Wacc.WVar(x._1))), optimise(stmts))
  }).filter(f => !f.stmts.isEmpty).toList
  val (_, waccStmts) = getInstrs(mainfunc, true, consts)
  val optimisedWaccStmts = optimise(waccStmts)
  val res = prettyPrint(fs, optimisedWaccStmts)
  println(res)
  res
}
  

