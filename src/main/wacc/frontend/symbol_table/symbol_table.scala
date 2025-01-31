package wacc.frontend.symbol

import wacc.frontend.ast.*
import parsley.Result
import wacc.error.WaccError

object symbol_table {
  def symbol_table(original: ParseTree): Result[WaccError, AST] = {
    val scope: Scope = Map()
    Program[Scoped](original.funcs.map { f =>
       Func[Scoped](f.t, f.ident, f.params, createScope(f.stmts, scope)) },
        createScope(original.stmts, scope))
  }

  def createScope(x: Raw, parent: Scope): Scoped = {
    @annotation.tailrec
    def process(stmts: List[Stmt[Raw]], cur: Scope, acc: List[Stmt[Scoped]]): (List[Stmt[Scoped]], Scope) = stmts match {
      case Nil => (acc.reverse, cur)

      case Stmt.Declare(t, ident, rvalue) :: rest =>
        if (cur.contains(ident)) {
          val newScope = cur - ident
          val scopedDecl = createScope(Raw(List(Stmt.Declare(t, ident, rvalue))), newScope)
          val scopedRest = createScope(Raw(rest), cur)
          process(Nil, cur, (Stmt.Begin(scopedDecl) :: scopedRest.stmts) ::: acc)
        } else {
          val newScope = cur + (ident -> Symbol(t))
          process(rest, newScope, Stmt.Declare(t, ident, rvalue).asInstanceOf[Stmt[Scoped]] :: acc)
        }

      case Stmt.Asgn(l, r) :: rest =>
        def verifyIdentifiers(e: Expr): Unit = e match {
          case Expr.Identifier(ident) if true => 
            System.exit(200)
          case _ =>
        }
        
        verifyIdentifiers(l)
        verifyIdentifiers(r)
        process(rest, cur, Stmt.Asgn(l, r).asInstanceOf[Stmt[Scoped]] :: acc)

      case Stmt.If(cond, thenBranch, elseBranch) :: rest =>
        val thenScope = createScope(thenBranch, cur)
        val elseScope = createScope(elseBranch, cur)
        process(rest, cur, Stmt.If(cond, thenScope, elseScope) :: acc)

      case Stmt.While(cond, body) :: rest =>
        val loopBody = createScope(body, cur)
        process(rest, cur, Stmt.While(cond, loopBody) :: acc)

      case Stmt.Begin(body) :: rest =>
        val blockScope = createScope(body, cur)
        process(rest, cur, Stmt.Begin(blockScope) :: acc)

      case stmt :: rest =>
        process(rest, cur, stmt.asInstanceOf[Stmt[Scoped]] :: acc)
    }

    val (scopedStmts, finalScope) = process(x.stmts, parent, Nil)
    Scoped(scopedStmts, finalScope)
  }
}
