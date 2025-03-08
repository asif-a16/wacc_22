package wacc.decompiler.backend

import wacc.decompiler.frontend.DeInstr
import wacc.decompiler.backend.cfa.cfa
import wacc.decompiler.backend.map.demap
import wacc.frontend.ast.Program
import wacc.frontend.ast.Func
import wacc.frontend.ast.Raw

def decodegen(instrs: Seq[DeInstr]): String = {
  val cfafuncs = cfa(instrs)
  val funcs = cfafuncs.map(demap)

  // Split funcs into main and other functions (if any)
  val main: Raw = funcs.find(_.ident.ident == "main").get.stmts
  // val others: List[Func[Raw]] = funcs.filter(_.ident.ident != "main").toList
  val others: List[Func[Raw]] = List()


  // Construct program
  val program = Program(others, main)


  given ident: Int = 0
  println(program.prettyPrint)
  ""
}
