package wacc.backend.optimisation

import wacc.backend._

import wacc.frontend.ast._
import wacc.frontend.ast.Stmt.Declare
import wacc.frontend.ast.Stmt.Asgn

class TailRecursionOptimisation {

    var currentFuncIdent: Ident = Ident("")

    def tailRecursionOpimisation(ast: AST): AST = {
        for (func <- ast.funcs) {
            if (isTailRecursive(func.stmts.stmts.reverse)) {
                currentFuncIdent = func.ident
                // Replace the function with a loop
            }
        }
        ast
    }


    /**
     * Checks if a given list of statements (in reverse order) is tail-recursive.
     *
     * A function is considered tail-recursive if the final action of the function
     * is a call to itself. This function examines the reversed list of statements
     * to determine if the function is tail-recursive.
     *
     * @param reversedBody A list of statements in reverse order to be checked for tail recursion.
     * @return True if the function is tail-recursive, false otherwise.
     */
    private def isTailRecursive(reversedBody: List[Stmt.Stmt[SymbolTabled]]): Boolean = reversedBody match {
        case Stmt.Skip :: stmts => isTailRecursive(stmts)
        
        // TODO: there can be skips between return and declare (remove all skips before hand?)
        // type x = call f()
        // return x
        case Stmt.Return(Expr.Identifier(ident)) :: Declare(_, i, Expr.Call(funcIdent, _)) :: stmts => 
            ident == i && funcIdent == currentFuncIdent

        // x = call f()
        // return x
        case Stmt.Return(Expr.Identifier(e1)) :: Asgn(Expr.Identifier(e2), Expr.Call(ident, _)) :: stmts => 
            e1 == e2 && ident == currentFuncIdent
        
        // the stmts are semantically and syntactically correct, so we can assume
        // both branches should end in return should it ever reach this case
        case Stmt.If(_, s1, s2) :: stmts => isTailRecursive(s1.stmts.reverse) || isTailRecursive(s2.stmts.reverse)

        // TODO: while loops can also be tail recursive
        case Stmt.While(_, _) :: stmts => false
        case Stmt.Begin(s) :: stmts => isTailRecursive(s.stmts.reverse)

        // something else is at the end of the function
        case _ => false
    }
}
