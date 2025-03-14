package wacc.decompiler.backend

import wacc.decompiler.backend.cfa.cfa
import wacc.decompiler.frontend.DeInstr
import wacc.decompiler.backend.cfa.CFAFunction
import wacc.decompiler.backend.map._
import wacc.decompiler.backend.post.postStmts
import wacc.decompiler.backend.post.optimise

def getInstrs(func: CFAFunction)(using consts: Map[String, WaccExpr]): Seq[WaccStmt] = {
  val procced = aet.Converter.processFunction(func, consts.keySet)
  val stmts = map.mapFunc(procced.toList)
  postStmts(typed(stmts, Map()))
}

def decodegen(instrs: Seq[DeInstr]): String = {
  val (funcs, consts) = pre.splitFuncs(instrs)
  val (mainfunc, cfafuncs) = cfa(funcs)
  given c: Map[String, WaccExpr] = consts
  val fs = cfafuncs.map(f => {
    Wacc.WFunc(Type.TNone, f.name, Nil, getInstrs(f))
  }).filter(f => !f.stmts.isEmpty).toList
  val waccStmts = getInstrs(mainfunc)
  val optimisedWaccStmts = optimise(waccStmts)
  val res = prettyPrint(fs, optimisedWaccStmts)
  println(res)
  res
}
  

