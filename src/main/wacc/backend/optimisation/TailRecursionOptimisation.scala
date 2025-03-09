package wacc.backend.optimisation

import wacc.backend._

import wacc.frontend.ast._

def tailRecursionOpimisation(ast: AST): AST = {
    for (func <- ast.funcs) {
        if (isTailRecursive(func.stmts.stmts.reverse)) {
            // Replace the function with a loop
        }
    }
    ast
}

def isTailRecursive(reversedBody: List[Stmt.Stmt[SymbolTabled]]): Boolean = reversedBody match {
    case Stmt.Skip :: stmts => isTailRecursive(stmts)
    case Stmt.Return(_) :: stmts => false
    case Stmt.If(_, _, _) :: stmts => false
    case Stmt.While(_, _) :: stmts => false
    case Stmt.Begin(_) :: stmts => false
    case _ => false
}
