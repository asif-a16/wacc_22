package wacc.decompiler.backend

import wacc.decompiler.backend.cfa.cfa
import wacc.decompiler.frontend.DeInstr
import wacc.frontend.ast.Func
import wacc.frontend.ast.Type
import wacc.frontend.ast.Ident
import wacc.frontend.ast.Param
import wacc.frontend.ast.Raw
import wacc.frontend.ast.Expr.Expr

def decodegen(instrs: Seq[DeInstr]): String = {
  val (funcs, consts) = splitFuncs(instrs)
  val cfafuncs = cfa(funcs)
  given c: Map[String, Expr] = consts
  val fs = cfafuncs.map(f => {
    val procced = aet.Converter.processFunction(f, consts.keySet)
    val stmts = map.mapInstrs(procced.toList)
    Func(Type.TUnknown(), Ident(f.name): Ident, Nil: List[Param], Raw(stmts): Raw): Func[Raw]
  })
  fs.foreach(f => println(f.prettyPrint(0)))


  ""
}
