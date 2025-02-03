package wacc.frontend

import wacc.frontend.ast.AST
import parsley.{Result, Success, Failure}
import wacc.error.WaccError.SemanticError
import wacc.frontend.ast.{Stmt, Scoped, Expr}

def semantic(ast: AST): Result[List[SemanticError], AST] = {
  val stmts = ast.stmts.stmts
  val errors = stmts.map(checkStmt).collect { case Left(err) => err }
  return if (errors.isEmpty) Success(ast) else Failure(errors)
}

def checkStmt(stmt: Stmt[Scoped]): Either[SemanticError, Unit] = stmt match {
  case Stmt.Skip => Right(())
  case Stmt.Asgn(lhs, rhs) => check(lhs, rhs)
  case Stmt.Read(variable) => Right(())
  case Stmt.Free(expr) => Right(())
  case Stmt.Return(expr) => Right(())
  case Stmt.Exit(expr) => Right(())
  case Stmt.Print(expr) => Right(())
  case Stmt.Println(expr) => Right(())
  case Stmt.If(cond, thenStmt, elseStmt) => Right(())
  case Stmt.While(cond, body) => Right(())
  case Stmt.Begin(body) => Right(())
  case Stmt.Declare(t, ident, rvalue) => Right(())
}

def check(lhs: Expr, rhs: Expr): Either[SemanticError, Unit] = Right(())