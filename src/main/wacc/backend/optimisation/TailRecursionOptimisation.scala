package wacc.backend.optimisation

import wacc.frontend.ast._
import wacc.frontend.ast.Stmt.Declare
import wacc.frontend.ast.Stmt.Asgn
import wacc.frontend.ast.Stmt.Return
// import scala.annotation.tailrec

class TailRecursionOptimisation {

    var currentFuncIdent: Ident = Ident("")

    def tailRecursionOpimisation(ast: AST): AST = {
        for (func <- ast.funcs) {
            currentFuncIdent = func.ident
            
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
    //TODO: CHECK FOR CALLS TO THE RECURSIVE FUNCTION WITHIN THE EXPRESSIONS!!!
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
    

    /**
     * Transforms a given function to an iterative version by wrapping its body in a while loop.
     *
     * This method takes a function represented by `Func[SymbolTabled]` and modifies its statements
     * to be executed within an infinite while loop.
     *
     * @param func The function to be transformed, represented by `Func[SymbolTabled]`.
     * @return A new function with its body wrapped in an infinite while loop.
     */
    private def transformToIterative(func: Func[SymbolTabled]): Func[SymbolTabled] =
        val st = funcReplacement(func.stmts)
        // adds a while loop around the function body
        val rst = SymbolTabled(List(Stmt.While(Expr.BoolLiteral(true)(0,0),st)(0,0)), st.table)
        Func(func.t, func.ident,func.params,rst)(func.pos)
    
    private def funcReplacement(st: SymbolTabled): SymbolTabled = 
        val stmts = st.stmts
        val retStmts: List[Stmt.Stmt[SymbolTabled]] = List()
        val table = st.table

        stmts.match {
            case Stmt.Declare(t, i, Expr.Call(fIdent, es)) :: Stmt.Return(Expr.Identifier(i2)) :: stmts if (i == i2) => 
                if (fIdent == currentFuncIdent) {
                    // make expressions for the parameters
                    
                } else {
                    // leave the call alone
                    
                }

        }
        st
        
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
