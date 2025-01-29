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
      case Stmt.Declare(t, ident, rvalue) =>
        val symbol = Symbol(t)
        val newScope = parent.add(ident, symbol)
        Stmt.Declare(t, ident, rvalue).asInstanceOf[Stmt[Scoped]]
      
      case Stmt.Asgn(l, r) =>
        l match {
          case Expr.Identifier(ident) =>
            if (!parent.table.contains(ident)) {
              println(s"$ident where")
            }
        }
        Stmt.Asgn(l, r).asInstanceOf[Stmt[Scoped]]
    }
  }
}