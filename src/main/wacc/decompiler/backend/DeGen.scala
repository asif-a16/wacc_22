package wacc.decompiler.backend

import wacc.decompiler.backend.cfa.cfa
import wacc.decompiler.frontend.DeInstr
import wacc.decompiler.backend.cfa.CFAFunction
import wacc.decompiler.backend.map._
import wacc.decompiler.backend.post.postStmts
import wacc.decompiler.backend.post.optimise

def getInstrs(func: CFAFunction, main: Boolean)(using consts: Map[String, WaccExpr]): (Type, Seq[WaccStmt]) = {
  val procced = aet.Converter.processFunction(func, consts.keySet, main)
  val stmts = map.mapFunc(procced.toList)
  val (t, stmts2) = typed(stmts, Map())
  (t, postStmts(stmts2))
}

def decodegen(instrs: Seq[DeInstr]): String = {
  val (funcs, consts) = pre.splitFuncs(instrs)
  val (mainfunc, cfafuncs) = cfa(funcs)
  given c: Map[String, WaccExpr] = consts
  val fs = cfafuncs.map(f => {
    val (t, stmts) = getInstrs(f, false)
    Wacc.WFunc(t, f.name, Nil, optimise(stmts))
  }).filter(f => !f.stmts.isEmpty).toList
  val (_, waccStmts) = getInstrs(mainfunc, true)
  val optimisedWaccStmts = optimise(waccStmts)
  val res = prettyPrint(fs, optimisedWaccStmts)
  println(res)
  res
}
  

