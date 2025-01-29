package wacc.frontend.symbol

import wacc.frontend.parser.parse_tree.*
import wacc.frontend.parser.parse_tree.Scopeable.*

object symbol {
  def symbol(original: Program[Raw]): Program[Scoped] = {
    val scope = Scope(Map())
    Program[Scoped](original.funcs.map { f =>
      Func[Scoped](f.t, f.ident, f.params, createScope(f.stmts, scope)) 
    }, createScope(original.stmts, scope))
  }

  def createScope(x: List[Stmt[Raw]], parent: Scope): List[Stmt[Scoped]] = {
    x.map {
      case Stmt.Skip => Stmt.Skip
    }
  }
}