package wacc.frontend.symbol

import wacc.frontend.ast.*
import wacc.error.WaccError
import parsley.Result
import parsley.Failure
import parsley.Success

object symbol_table {

  case class Errorable[T](
      val value: T,
      val errors: List[WaccError.SemanticError]
  )

  def symbol(
      original: ParseTree
  ): Result[List[WaccError.SemanticError], AST] = {
    symbol_table(original) match {
      case Errorable(ast, Nil)  => Success(ast)
      case Errorable(_, errors) => Failure(errors)
    }
  }

  def symbol_table(original: ParseTree): Errorable[AST] = {
    val funcScopes = original.funcs.map { f =>
      val scope =
        createScope(f.stmts, f.params.map(p => p.ident -> Symbol(p.t)).toMap)
      Errorable(Func(f.t, f.ident, f.params, scope.value), scope.errors)
    }
    val mainScope = createScope(original.stmts, Map())

    Errorable(
      Program[Scoped](funcScopes.map(_.value), mainScope.value),
      funcScopes.foldLeft(mainScope.errors)(_ ::: _.errors)
    )
  }

  def createScope(x: Raw, parent: Scope): Errorable[Scoped] = {
    // @annotation.tailrec
    def process(
        stmts: List[Stmt[Raw]],
        cur: Errorable[Scope],
        acc: List[Stmt[Scoped]]
    ): Errorable[(List[Stmt[Scoped]], Scope)] = stmts match {
      case Nil => Errorable((acc.reverse, cur.value), cur.errors)

      case Stmt.Declare(t, ident, rvalue) :: rest =>
        if (cur.value.contains(ident)) {
          val newScope = cur.value - ident
          val scopedDecl =
            createScope(Raw(List(Stmt.Declare(t, ident, rvalue))), newScope)
          val scopedRest = createScope(Raw(rest), cur.value)
          val processed = process(
            Nil,
            cur,
            (Stmt.Begin(scopedDecl.value) :: scopedRest.value.stmts) ::: acc
          )
          Errorable(
            processed.value,
            scopedDecl.errors ::: scopedRest.errors ::: processed.errors
          )
        } else {
          val newScope = cur.value + (ident -> Symbol(t))
          process(
            rest,
            Errorable(newScope, List.empty),
            Stmt.Declare(t, ident, rvalue).asInstanceOf[Stmt[Scoped]] :: acc
          )
        }

      case Stmt.Asgn(l, r) :: rest =>
        def verifyIdentifiers(e: Expr): Boolean = e match {
          case Expr.Identifier(ident) => cur.value.contains(ident)
          case _                      => true
        }

        var errors = List.empty[WaccError.SemanticError]
        if (!verifyIdentifiers(l) || !verifyIdentifiers(r)) {
          errors = List(
            WaccError.SemanticError(
              (0, 0),
              None,
              "Assignment to undeclared variable"
            )
          )
        }
        val processed =
          process(rest, cur, Stmt.Asgn(l, r).asInstanceOf[Stmt[Scoped]] :: acc)
        Errorable(
          processed.value,
          errors ::: processed.errors
        )

      case Stmt.If(cond, thenBranch, elseBranch) :: rest =>
        val thenScope = createScope(thenBranch, cur.value)
        val elseScope = createScope(elseBranch, cur.value)
        val processed = process(
          rest,
          cur,
          Stmt.If(cond, thenScope.value, elseScope.value) :: acc
        )
        Errorable(
          processed.value,
          thenScope.errors ::: elseScope.errors ::: processed.errors
        )

      case Stmt.While(cond, body) :: rest =>
        val loopBody = createScope(body, cur.value)
        val processed =
          process(rest, cur, Stmt.While(cond, loopBody.value) :: acc)
        Errorable(
          processed.value,
          loopBody.errors ::: processed.errors
        )

      case Stmt.Begin(body) :: rest =>
        val blockScope = createScope(body, cur.value)
        val processed = process(rest, cur, Stmt.Begin(blockScope.value) :: acc)
        Errorable(
          processed.value,
          blockScope.errors ::: processed.errors
        )

      case stmt :: rest =>
        process(rest, cur, stmt.asInstanceOf[Stmt[Scoped]] :: acc)
    }

    val processed = process(x.stmts, Errorable(parent, List.empty), Nil)
    Errorable(Scoped(processed.value._1, processed.value._2), processed.errors)
  }
}
