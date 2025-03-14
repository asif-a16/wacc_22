package wacc.decompiler.backend

import wacc.decompiler.backend.cfa.cfa
import wacc.decompiler.frontend.DeInstr
import wacc.decompiler.backend.cfa.CFAFunction
import wacc.decompiler.backend.map._
import wacc.decompiler.backend.post.postStmts
import wacc.decompiler.backend.post.optimise

def getInstrs(
    func: CFAFunction,
    main: Boolean,
    params: Seq[(String, Type)],
    consts: Map[String, WaccExpr]
): (Type, Seq[WaccStmt]) = {
  given Map[String, WaccExpr] = consts
  val procced = aet.Converter.processFunction(func, params, consts.keySet, main)
  val stmts = map.mapFunc(procced.toList)
  val (t, stmts2) = typed(stmts, consts.map((x, y) => (x, Type.TNone)))

  val stmts3 = stmts2.filter {
    case Wacc.WDeclare(_, Wacc.WVar(id), _) if consts.keySet.contains(id) =>
      false
    case _ => true
  }

  (t, postStmts(stmts3))
}

def decodegen(instrs: Seq[DeInstr]): String = {
  // Phase 1:
  val (funcs, consts) = pre.splitFuncs(instrs)
  val (mainfunc, cfafuncs) = cfa(funcs)

  // Phase 2:
  val ss = (cfafuncs :+ mainfunc)
    .map(f => {
      getInstrs(f, false, Nil, consts)._2
    })
    .flatten
  val args = pre.findArgs(ss)

  // Phase 3:
  val fs = cfafuncs
    .map(f => {
      val extra = args.getOrElse(f.name, Seq())
      val (t, stmts) = getInstrs(
        f,
        false,
        extra.map(x => (x._1, x._2)),
        consts ++ extra.map(x => (x._1 -> x._3)).toMap
      )
      Wacc.WFunc(
        t,
        f.name,
        extra.map(x => (x._2, Wacc.WVar(x._1))),
        optimise(stmts)
      )
    })
    .filter(f => !f.stmts.isEmpty)
    .toList
  val (_, waccStmts) = getInstrs(mainfunc, true, Nil, consts)

  var optimisedWaccStmts = optimise(waccStmts)
  if optimisedWaccStmts.isEmpty then optimisedWaccStmts = Seq(Wacc.WSkip())

  // Phase 4:
  val res = prettyPrint(fs, optimisedWaccStmts)
  println(res)
  res
}
