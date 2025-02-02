package wacc.frontend.symbol

import wacc.frontend.ast.*
import wacc.error.WaccError
import parsley.Result
import parsley.Failure
import parsley.Success

object symbol_table {

  case class Errorable[T](val value: T, val errors: List[WaccError.SemanticError])

  def symbol(original: ParseTree): Result[List[WaccError.SemanticError], AST] = {
    symbol_table(original) match {
      case Errorable(ast, Nil) => Success(ast)
      case Errorable(_, errors) => Failure(errors)
    }
  }

  def symbol_table(original: ParseTree): Errorable[AST] = {
    val funcScopes = original.funcs.map { f =>
      val scope = createScope(f.stmts, f.params.map(p => p.ident -> Symbol(p.t)).toMap)
      Errorable(Func(f.t, f.ident, f.params, scope.value), scope.errors)
    }

    val mainScope = createScope(original.stmts, Map())
    val allErrors = funcScopes.flatMap(_.errors) ::: mainScope.errors

    Errorable(Program[Scoped](funcScopes.map(_.value), mainScope.value), allErrors)
  }

  def createScope(x: Raw, parent: Scope): Errorable[Scoped] = {
    def verifyIdentifiers(e: Expr, scope: Scope): Boolean = e match {
      case Expr.Identifier(ident) => scope.contains(ident)
      case _                      => true
    }

    @annotation.tailrec
    def process(
        stmts: List[Stmt[Raw]],
        cur: Errorable[Scope],
        acc: List[Stmt[Scoped]],
        errorsAcc: List[WaccError.SemanticError]
    ): Errorable[(List[Stmt[Scoped]], Scope)] = stmts match {
      case Nil => Errorable((acc, cur.value), cur.errors ::: errorsAcc)

      case Stmt.Declare(t, ident, rvalue) :: rest =>
        if (cur.value.contains(ident)) {
          val newScope = cur.value - ident
          val scopedDecl = createScope(Raw(List(Stmt.Declare(t, ident, rvalue))), newScope)
          val scopedRest = createScope(Raw(rest), cur.value)
          process(
            Nil,
            cur,
            Stmt.Begin(scopedDecl.value) :: scopedRest.value.stmts ::: acc,
            scopedDecl.errors ::: scopedRest.errors ::: errorsAcc
          )
        } else {
          val newScope = cur.value + (ident -> Symbol(t))
          process(
            rest,
            Errorable(newScope, List.empty),
            Stmt.Declare(t, ident, rvalue).asInstanceOf[Stmt[Scoped]] :: acc,
            errorsAcc
          )
        }

      case Stmt.Asgn(l, r) :: rest =>
          val newErrors = if (!verifyIdentifiers(l, cur.value) || 
                             !verifyIdentifiers(r, cur.value)) {
            val error = WaccError.SemanticError((0, 0), None, "Assignment to undeclared variable")
            error :: errorsAcc
          } else errorsAcc
          
          return process(
            rest, 
            cur, 
            Stmt.Asgn(l, r).asInstanceOf[Stmt[Scoped]] :: acc, 
            newErrors
          )

      case Stmt.If(cond, thenBranch, elseBranch) :: rest =>
        val thenScope = createScope(thenBranch, cur.value)
        val elseScope = createScope(elseBranch, cur.value)
        process(
          rest,
          cur,
          Stmt.If(cond, thenScope.value, elseScope.value) :: acc,
          thenScope.errors ::: elseScope.errors ::: errorsAcc
        )

      case Stmt.While(cond, body) :: rest =>
        val loopBody = createScope(body, cur.value)
        process(rest, cur, Stmt.While(cond, loopBody.value) :: acc, loopBody.errors ::: errorsAcc)

      case Stmt.Begin(body) :: rest =>
        val blockScope = createScope(body, cur.value)
        process(rest, cur, Stmt.Begin(blockScope.value) :: acc, blockScope.errors ::: errorsAcc)

      case stmt :: rest =>
        process(rest, cur, stmt.asInstanceOf[Stmt[Scoped]] :: acc, errorsAcc)
    }

    val processed = process(x.stmts, Errorable(parent, List.empty), Nil, Nil)
    Errorable(Scoped(processed.value._1.reverse, processed.value._2), processed.errors)
  }
}
