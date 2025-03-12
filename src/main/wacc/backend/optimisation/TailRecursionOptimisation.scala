package wacc.backend.optimisation

import wacc.frontend.ast._
import wacc.frontend.ast.Stmt.Declare
import wacc.frontend.ast.Stmt.Asgn
import wacc.frontend.ast.Stmt.Return

import scala.annotation.tailrec

class TailRecursionOptimisation {

    var currentFuncIdent: Ident = Ident("")
    var currentFuncParams: List[Param] = List()
    var noNonTailRecursiveCall: Boolean = true
    var recursiveCallFound: Boolean = false

    /**
     * Optimises the given AST by transforming tail-recursive functions into iterative functions.
     *
     * This method takes an AST and checks each function to see if it is tail-recursive. If a function
     * is tail-recursive, it is transformed into an iterative function.
     *
     * @param ast The AST to be optimised.
     * @return The optimised AST.
     */
    def optimise(ast: AST): AST = {
        val newFuncs = ast.funcs.map(func => {
            currentFuncIdent = func.ident
            currentFuncParams = func.params
            noNonTailRecursiveCall = true
            recursiveCallFound = false
            if (isTailRecursive(func.stmts.stmts) && recursiveCallFound) {
                transformToIterative(func)
            } else {
                func
            }
        })
        Program(newFuncs, ast.stmts)
    }

    /**
     * Checks if the final return statement is a recursive call.
     *
     * @param reversedBody A list of statements in reverse order to be checked for tail recursion.
     * @return True if the function is tail-recursive, false otherwise.
     */
    // TODO: ensure that no expressions otherwise contains a call to the recursive function
    private def isTailRecursive(body: List[Stmt.Stmt[SymbolTabled]]): Boolean = 
        if (!noNonTailRecursiveCall) false
        else {
            body match {
                // type i = f()
                // return i
                case Stmt.Declare(_,i,Expr.Call(fIdent,_)) :: Stmt.Return(Expr.Identifier(i2)) :: _ =>
                    if (i == i2 && fIdent == currentFuncIdent) {
                        recursiveCallFound = true
                        true
                    } else false

                // type i = f()  
                case Stmt.Declare(_,_,Expr.Call(fIdent,_)) :: stmts =>
                    if (fIdent == currentFuncIdent) {
                        noNonTailRecursiveCall = false
                        false
                    } else isTailRecursive(stmts)

                // i = recursive()
                // return i
                case Stmt.Asgn(i,Expr.Call(fIdent,_)) :: Stmt.Return(Expr.Identifier(i2)) :: _ =>
                    if (i == i2 && fIdent == currentFuncIdent) {
                        recursiveCallFound = true
                        true
                    } else false
                
                // i = recursive()
                case Stmt.Asgn(_,Expr.Call(fIdent,_)) :: stmts =>
                    if (fIdent == currentFuncIdent) {
                        noNonTailRecursiveCall = false
                        false
                    } else isTailRecursive(stmts)

                case Stmt.Return(_) :: _ => true

                case Stmt.If(_,stmts1,stmts2) :: stmts => 
                    (isTailRecursive(stmts1.stmts) && isTailRecursive(stmts2.stmts)) || isTailRecursive(stmts)

                // TODO: while
                case Stmt.While(_,stmts1) :: stmts2 => 
                    isTailRecursive(stmts1.stmts)
                    isTailRecursive(stmts2)

                case Stmt.Begin(stmts1) :: stmts2 => 
                    isTailRecursive(stmts1.stmts) || isTailRecursive(stmts2)
                
                // no need to set nonNonTailRecursiveCall to false
                // since exit does not hinder tail recursion???
                case Stmt.Exit(_) :: _ => false

                case _ :: stmts => isTailRecursive(stmts)

                case Nil => false
        }
    }

    
    /**
     * Transforms a tail-recursive function into an iterative function.
     *
     * This method takes a tail-recursive function and transforms it into an iterative function.
     *
     * @param func The tail-recursive function to be transformed.
     * @return The iterative function.
     */
    private def transformToIterative(func: Func[SymbolTabled]): Func[SymbolTabled] =
        varGencounter = 0
        val st = funcReplacement(func.stmts)
        Func(func.t, func.ident,func.params,st)(func.pos)
    
    /**
     * Replaces tail-recursive calls with a loop that updates the parameters.
     *
     * This method takes a list of statements and replaces tail-recursive calls with a loop that
     * updates the parameters of the function.
     *
     * @param st The list of statements to be processed.
     * @return The list of statements with tail-recursive calls replaced.
     */
    private def funcReplacement(st: SymbolTabled): SymbolTabled = 
        val stmts = st.stmts

        stmts match {
            case (a @ Stmt.Declare(t, i, Expr.Call(fIdent, es))) :: (b @ Stmt.Return(Expr.Identifier(i2))) :: _ if (i == i2) => 
                if (fIdent == currentFuncIdent) {
                    replaceParams(es, st.table)
                } else {
                    // leave the call alone
                    SymbolTabled(List(a, b), st.table)
                }

            case (a @ Stmt.Asgn(i, Expr.Call(fIdent, es))) :: (b @ Stmt.Return(Expr.Identifier(i2))) :: _ if (i == i2) =>
                if (fIdent == currentFuncIdent) {
                    replaceParams(es, st.table)             
                } else {
                    // leave the call alone
                    SymbolTabled(List(a, b), st.table)
                }
            
            case (a @ Stmt.Return(_)) :: _ =>
                SymbolTabled(List(a), st.table)
            
            case Stmt.If(e, s1, s2) :: ss =>
                val newS1 = funcReplacement(s1)
                val newS2 = funcReplacement(s2)
                SymbolTabled(List(Stmt.If(e, newS1, newS2)(0,0)), st.table) ++ funcReplacement(SymbolTabled(ss,st.table))
            
            case Stmt.While(e, stmt) :: ss => 
                val newStmts = funcReplacement(stmt)
                SymbolTabled(List(Stmt.While(e, newStmts)(0,0)), st.table) ++ funcReplacement(SymbolTabled(ss,st.table))

        
            case Stmt.Begin(stmt) :: ss =>
                val newStmts = funcReplacement(stmt)
                SymbolTabled(List(Stmt.Begin(newStmts)(0,0)), st.table) ++ funcReplacement(SymbolTabled(ss,st.table))
            
            case (a @ Stmt.Exit(_)) :: _ =>
                SymbolTabled(List(a), st.table)
            
            case s :: ss =>
                SymbolTabled(List(s), st.table) ++ funcReplacement(SymbolTabled(ss,st.table))
            
            case Nil => st
        }
    
    /**
     * Replaces the parameters of a function with the given expressions.
     *
     * This method takes a list of expressions and replaces the parameters of the current function
     * with the given expressions.
     *
     * @param es The list of expressions to be used as parameters.
     * @param table The symbol table to be updated.
     * @return The updated symbol table.
     */
    private def replaceParams(es: List[Expr.Expr], table: SymbolTable): SymbolTabled = {
        // make expressions for the parameters
        // val types = table._2.flatMap { case (_, function) => function.params }.toList

        var st: SymbolTabled = SymbolTabled(Nil, table)
        var loadParams: SymbolTabled = SymbolTabled(Nil, table)
        var newTable: SymbolTable = st.table

        currentFuncParams.zip(es).foreach { case (p,e) =>
            val v = varGen()
            newTable += (v -> Symbol.Variable(p.t))
            st :+= Stmt.Declare(p.t, v, e)(0,0)
            loadParams :+= Stmt.Asgn(Expr.Identifier(p.ident)(0,0), Expr.Identifier(v)(0,0))
        }

        st ++= loadParams
        st :+= Stmt.FuncContinue((0,0))

        SymbolTabled(st.stmts, newTable)
    }
    
    // generator for generating new variable names
    // used for replacing parameters
    private var varGencounter = 0
    private def varGen(): Ident = {
        varGencounter += 1
        Ident(s"_-tailRec$varGencounter")
    }
        
}

@tailrec
def f(n: Int): Int =
    while (n > 0) {
        if (n == 0) {
            return 2
        } else {
            return 3
        }
    }
    return f(n+1)
