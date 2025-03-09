package wacc.decompiler.backend

import wacc.decompiler.backend.cfa.cfa
import wacc.decompiler.frontend.DeInstr

def decodegen(instrs: Seq[DeInstr]): String = {
  val funcs = splitFuncs(instrs)
  val cfafuncs = cfa(funcs)
  val aets = cfafuncs.map(aet.Converter.processFunction(_))
  aets.map(aet => aet.map(println(_)))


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
