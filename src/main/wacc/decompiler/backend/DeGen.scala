package wacc.decompiler.backend

import wacc.decompiler.backend.cfa.cfa
import wacc.decompiler.frontend.DeInstr
import wacc.frontend.ast.Func
import wacc.frontend.ast.Type
import wacc.frontend.ast.Ident
import wacc.frontend.ast.Param
import wacc.frontend.ast.Raw

def decodegen(instrs: Seq[DeInstr]): String = {
  val funcs = splitFuncs(instrs)
  val cfafuncs = cfa(funcs)
  val aets = cfafuncs.map(aet.Converter.processFunction(_))
  val stms = aets.map(aet => map.mapInstrs(aet.toList))
  val fs = stms.map(s => Func(Type.TUnknown(), Ident("main"): Ident, Nil: List[Param], Raw(s): Raw): Func[Raw])
  given indent: Int = 0
  fs.foreach(f => println(f.prettyPrint))


  ""

  // // Split funcs into main and other functions (if any)
  // val main: Raw = funcs.find(_.ident.ident == "main").get.stmts
  // // val others: List[Func[Raw]] = funcs.filter(_.ident.ident != "main").toList
  // val others: List[Func[Raw]] = List()


  // // Construct program
  // val program = Program(others, main)


  // given ident: Int = 0
  // println(program.prettyPrint)
  // ""
}
