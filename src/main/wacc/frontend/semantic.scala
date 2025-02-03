package wacc.frontend

import wacc.frontend.ast.AST
import parsley.{Result, Success, Failure}
import wacc.error.WaccError.SemanticError
import wacc.frontend.ast.{Stmt, Scoped, Expr}

def semantic(ast: AST): Result[List[SemanticError], AST] = {
  val stmts = ast.stmts.stmts
  val errors = stmts.flatMap(checkStmt)
  return if (errors.isEmpty) Success(ast) else Failure(errors)
}

def checkStmt(stmt: Stmt[Scoped]): Option[SemanticError] = stmt match {
  case Stmt.Skip => None
  case Stmt.Asgn(lhs, rhs) => check(lhs, rhs)
  case Stmt.Read(variable) => None
  case Stmt.Free(expr) => None
  case Stmt.Return(expr) => None
  case Stmt.Exit(expr) => None
  case Stmt.Print(expr) => None
  case Stmt.Println(expr) => None
  case Stmt.If(cond, thenStmt, elseStmt) => None
  case Stmt.While(cond, body) => None
  case Stmt.Begin(body) => None
  case Stmt.Declare(t, ident, rvalue) => None
}

def check(lhs: Expr, rhs: Expr): Option[SemanticError] = None