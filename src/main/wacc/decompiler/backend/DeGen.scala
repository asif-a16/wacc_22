package wacc.decompiler.backend

import wacc.decompiler.backend.cfa.cfa
import wacc.decompiler.frontend.DeInstr
import wacc.frontend.ast.Func
import wacc.frontend.ast.Type
import wacc.frontend.ast.Ident
import wacc.frontend.ast.Param
import wacc.frontend.ast.Raw
import wacc.frontend.ast.Expr.Expr
import wacc.decompiler.backend.cfa.CFAFunction
import wacc.frontend.ast.Program

def getInstrs(func: CFAFunction)(using consts: Map[String, Expr]): Raw = {
  val procced = aet.Converter.processFunction(func, consts.keySet)
  val stmts = map.mapInstrs(procced.toList)
  Raw(stmts)
}

def decodegen(instrs: Seq[DeInstr]): String = {
  val (funcs, consts) = splitFuncs(instrs)
  val (mainfunc, cfafuncs) = cfa(funcs)
  given c: Map[String, Expr] = consts
  val fs = cfafuncs.map(f => {
    Func(Type.TUnknown(), Ident(f.name): Ident, Nil: List[Param], getInstrs(f)): Func[Raw]
  }).filter(f => !f.stmts.stmts.isEmpty).toList

  val prog = Program(fs, getInstrs(mainfunc))
  prog.prettyPrint(0)
}
  

