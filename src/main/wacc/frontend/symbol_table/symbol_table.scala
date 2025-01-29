package wacc.frontend.symbol

import wacc.frontend.parser.parse_tree.*
import wacc.frontend.parser.parse_tree.Scopeable.*

object symbol_table {
  def symbol_table(original: Program[Raw]): Program[Scoped] = {
    val scope: Scope = Map()
    Program[Scoped](original.funcs.map { f =>
       Func[Scoped](f.t, f.ident, f.params, createScope(f.stmts, scope)) },
        createScope(original.stmts, scope))
  }

  def createScope(x: Raw, parent: Scope): Scoped = {
    val cur = Map.newBuilder[String, Symbol]
    val scopedStmts = x.stmts.map {
      case Stmt.Declare(t, ident, rvalue) =>
        cur += (ident -> Symbol(t))
        Stmt.Declare(t, ident, rvalue)

      case Stmt.If(cond, thenBranch, elseBranch) =>
        val thenScope = createScope(thenBranch, cur.result)
        val elseScope = createScope(elseBranch, cur.result)
        Stmt.If(cond, thenScope, elseScope)

      case Stmt.While(cond, body) => Stmt.While(cond, createScope(body, cur.result))
      case Stmt.Begin(body) => Stmt.Begin(createScope(body, cur.result))
      case stmt => stmt
    }.map(_.asInstanceOf[Stmt[Scoped]])
    return Scoped(scopedStmts, parent ++ cur.result)
  }
}