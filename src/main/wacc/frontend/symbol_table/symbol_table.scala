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
        currentScope: Errorable[Scope],
        scopedStatements: List[Stmt[Scoped]],
        collectedErrors: List[WaccError.SemanticError]
    ): Errorable[(List[Stmt[Scoped]], Scope)] = {
      if (stmts.isEmpty) {
        return Errorable(
          (scopedStatements.reverse, currentScope.value), 
          currentScope.errors ::: collectedErrors
        )
      }

      val (stmt, rest) = (stmts.head, stmts.tail)

      stmt match {
        case Stmt.Declare(t, ident, rvalue) =>
          if (currentScope.value.contains(ident)) {
            val newScope = currentScope.value - ident
            val scopedDecl = createScope(Raw(List(stmt)), newScope)
            val scopedRest = createScope(Raw(rest), currentScope.value)
            val newErrors = scopedDecl.errors ::: scopedRest.errors ::: collectedErrors
            val newStatements = Stmt.Begin(scopedDecl.value) :: scopedRest.value.stmts ::: scopedStatements
            return process(Nil, currentScope, newStatements, newErrors)
          }

          val newScope = currentScope.value + (ident -> Symbol(t))
          val newStmt = stmt.asInstanceOf[Stmt[Scoped]]
          return process(rest, Errorable(newScope, List.empty), newStmt :: scopedStatements, collectedErrors)

        case Stmt.Asgn(l, r) =>
          val newErrors = if (!verifyIdentifiers(l, currentScope.value) || 
                             !verifyIdentifiers(r, currentScope.value)) {
            val error = WaccError.SemanticError((0, 0), None, "Assignment to undeclared variable")
            error :: collectedErrors
          } else collectedErrors
          
          return process(
            rest, 
            currentScope, 
            stmt.asInstanceOf[Stmt[Scoped]] :: scopedStatements, 
            newErrors
          )

        case Stmt.If(cond, thenBranch, elseBranch) =>
          val thenScope = createScope(thenBranch, currentScope.value)
          val elseScope = createScope(elseBranch, currentScope.value)
          val newErrors = thenScope.errors ::: elseScope.errors ::: collectedErrors
          return process(
            rest,
            currentScope,
            Stmt.If(cond, thenScope.value, elseScope.value) :: scopedStatements,
            newErrors
          )

        case Stmt.While(cond, body) =>
          val loopBody = createScope(body, currentScope.value)
          return process(
            rest, 
            currentScope, 
            Stmt.While(cond, loopBody.value) :: scopedStatements, 
            loopBody.errors ::: collectedErrors
          )

        case Stmt.Begin(body) =>
          val blockScope = createScope(body, currentScope.value)
          return process(
            rest,
            currentScope,
            Stmt.Begin(blockScope.value) :: scopedStatements,
            blockScope.errors ::: collectedErrors
          )

        case _ =>
          process(
            rest, 
            currentScope, 
            stmt.asInstanceOf[Stmt[Scoped]] :: scopedStatements, 
            collectedErrors
          )
      }
    }

    val Errorable((stmts, scope), errors) = 
      process(x.stmts, Errorable(parent, List.empty), Nil, Nil)
      
    Errorable(Scoped(stmts, scope), errors)
  }
}
