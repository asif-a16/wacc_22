package wacc.frontend.symbol

import wacc.frontend.parser.parse_tree.*
import wacc.frontend.parser.parse_tree.Scopeable.*

object symbol_table {
  def symbol_table(original: Program[Raw]): Program[Scoped] = {
    val scope: Scope = Map()
    val s = Program[Scoped](original.funcs.map { f =>
       Func[Scoped](f.t, f.ident, f.params, createScope(f.stmts, scope)) },
        createScope(original.stmts, scope))

    println(s)
    s
  }

  def createScope(x: Raw, parent: Scope): Scoped = {
    def process(stmts: List[Stmt[Raw]], cur: Scope): (List[Stmt[Scoped]], Scope) = stmts match {
      case Nil => (Nil, cur)

      case Stmt.Declare(t, ident, rvalue) :: rest =>
        if (cur.contains(ident)) {
          val newScope = cur - ident
          val scopedDecl = createScope(Raw(List(Stmt.Declare(t, ident, rvalue))), newScope)
          val scopedRest = createScope(Raw(rest), cur)
          (Stmt.Begin(scopedDecl) :: scopedRest.stmts, cur)
        } else {
          val newScope = cur + (ident -> Symbol(t))
          val (processedRest, finalScope) = process(rest, newScope)
          (Stmt.Declare(t, ident, rvalue).asInstanceOf[Stmt[Scoped]] :: processedRest, finalScope)
        }

      case Stmt.If(cond, thenBranch, elseBranch) :: rest =>
        val thenScope = createScope(thenBranch, cur)
        val elseScope = createScope(elseBranch, cur)
        val (processedRest, finalScope) = process(rest, cur)
        (Stmt.If(cond, thenScope, elseScope) :: processedRest, finalScope)

      case Stmt.While(cond, body) :: rest =>
        val loopBody = createScope(body, cur)
        val (processedRest, finalScope) = process(rest, cur)
        (Stmt.While(cond, loopBody) :: processedRest, finalScope)

      case Stmt.Begin(body) :: rest =>
        val blockScope = createScope(body, cur)
        val (processedRest, finalScope) = process(rest, cur)
        (Stmt.Begin(blockScope) :: processedRest, finalScope)

      case stmt :: rest =>
        val (processedRest, finalScope) = process(rest, cur)
        (stmt.asInstanceOf[Stmt[Scoped]] :: processedRest, finalScope)
    }

    val (scopedStmts, finalScope) = process(x.stmts, parent)
    Scoped(scopedStmts, finalScope)
  }
}
