package wacc.backend.optimisation

import wacc.backend._

import wacc.frontend.ast._
import wacc.frontend.ast.Stmt.Declare
import wacc.frontend.ast.Stmt.Asgn
import scala.annotation.tailrec
import wacc.error.FunctionCallError.b

class TailRecursionOptimisation {

    var currentFuncIdent: Ident = Ident("")

    // type (e1, e2)
    // e1 is the expression for e2 to be returned
    var baseCase: Seq[(Expr.Expr, Expr.Expr)] = Seq()
    var recursiveCase: Seq[(Expr.Expr, Expr.Expr)] = Seq()

    // base cases and recursive return cases found from propagated from the top
    var topRets: Seq[Expr.Expr] = Seq()
    // base cases and recursive return cases found from propagated from the bottom
    var bottomRets: Seq[Expr.Expr] = Seq()

    def tailRecursionOpimisation(ast: AST): AST = {
        for (func <- ast.funcs) {
            currentFuncIdent = func.ident
            baseCase = Seq()
            recursiveCase = Seq()
            bottomRets = Seq()
            
            if (isTailRecursive(func.stmts.stmts.reverse)) {
                //transform from recursive to iterative
            }
        }
        ast
    }

    /**
     * Checks if the final return statement is a recursive call.
     *
     * @param reversedBody A list of statements in reverse order to be checked for tail recursion.
     * @return True if the function is tail-recursive, false otherwise.
     */
    private def isTailRecursive(body: List[Stmt.Stmt[SymbolTabled]]): Boolean = body match {
        
        // type i = f()
        // return i
        case Stmt.Declare(_,i,Expr.Call(fIdent,_)) :: Stmt.Return(Expr.Identifier(i2)) :: _ =>
            i == i2 && fIdent == currentFuncIdent

        // type i = f()  
        case Stmt.Declare(_,_,Expr.Call(fIdent,_)) :: stmts =>
            fIdent != currentFuncIdent && isTailRecursive(stmts)

        // i = recursive()
        // return i
        case Stmt.Asgn(i,Expr.Call(fIdent,_)) :: Stmt.Return(Expr.Identifier(i2)) :: _ =>
            i == i2 && fIdent == currentFuncIdent
        
        // i = recursive()
        case Stmt.Asgn(_,Expr.Call(fIdent,_)) :: stmts =>
            fIdent != currentFuncIdent && isTailRecursive(stmts)

        case Stmt.Return(_) :: _ => true

        case Stmt.If(_,stmts1,stmts2) :: stmts => 
            (isTailRecursive(stmts1.stmts) && isTailRecursive(stmts2.stmts)) || isTailRecursive(stmts)

        // TODO: while
        // case Stmt.While(_,stmts1) :: stmts2 => ???

        case Stmt.Begin(stmts1) :: stmts2 => 
            isTailRecursive(stmts1.stmts) && isTailRecursive(stmts2)

        case _ :: stmts => isTailRecursive(stmts)

        case Nil => false
    }


}

// @tailrec
// def f(n: Int): Int =
//     while (n > 0) {
//         if (n == 0) {
//             return 1
//         } else {
//             return f(n - 1)
//         }
//     }
//     return 0
