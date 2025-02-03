package wacc.frontend

import wacc.frontend.ast.AST
import parsley.{Result, Success, Failure}
import wacc.error.WaccError.SemanticError
import wacc.frontend.ast.Stmt
import wacc.frontend.ast.Scoped

def semantic(ast: AST): Result[List[SemanticError], AST] = {
  val stmts = ast.stmts.stmts
  val errors = stmts.map(checkStmt).collect { case Left(err) => err }
  return if (errors.isEmpty) Success(ast) else Failure(errors)
}

def checkStmt(stmt: Stmt[Scoped]): Either[SemanticError, Unit] = {
  Right(())
}
