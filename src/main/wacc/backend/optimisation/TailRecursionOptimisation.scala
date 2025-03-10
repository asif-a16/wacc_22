package wacc.backend.optimisation

import wacc.frontend.ast._
import wacc.frontend.ast.Stmt.Declare
import wacc.frontend.ast.Stmt.Asgn
import wacc.frontend.ast.Stmt.Return
import wacc.frontend.ast.Symbol.Variable
import wacc.frontend.parser.lexer.nonlexeme.symbol

// import scala.annotation.tailrec

class TailRecursionOptimisation {

    var currentFuncIdent: Ident = Ident("")
    var currentFuncParams: List[Param] = List()

    def tailRecursionOpimisation(ast: AST): AST = {
        for (func <- ast.funcs) {
            currentFuncIdent = func.ident
            currentFuncParams = func.params
            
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
        varGencounter = 0
        val st = funcReplacement(func.stmts)
        // adds a while loop around the function body
        val rst = SymbolTabled(List(Stmt.While(Expr.BoolLiteral(true)(0,0),st)(0,0)), st.table)
        Func(func.t, func.ident,func.params,rst)(func.pos)
    
    private def funcReplacement(st: SymbolTabled): SymbolTabled = 
        val stmts = st.stmts

        stmts.match {
            case (a @ Stmt.Declare(t, i, (b @ Expr.Call(fIdent, es)))) :: Stmt.Return(Expr.Identifier(i2)) :: _ if (i == i2) => 
                if (fIdent == currentFuncIdent) {
                    replaceParams(st, es)       
                } else {
                    // leave the call alone
                    st
                }

            case (Stmt.Asgn(i, Expr.Call(fIdent, es))) :: Stmt.Return(Expr.Identifier(i2)) :: _ if (i == i2) =>
                if (fIdent == currentFuncIdent) {
                    replaceParams(st, es)               
                } else {
                    // leave the call alone
                    st
                }
            
            case (a @ Stmt.Return(_)) :: _ =>
                // replace the return statement with a continue
                st <+> a
            
            case Stmt.If(e, s1, s2) :: ss =>
                val st1 = SymbolTabled(List(), st.table)
                val newS1 = funcReplacement(s1)
                val newS2 = funcReplacement(s2)
                val temp = st <+> Stmt.If(e, newS1, newS2)(st.pos)// <+> funcReplacement(SymbolTabled(ss,st.table))

        }
        st
    
    private def replaceParams(st: SymbolTabled, es: List[Expr.Expr]): SymbolTabled = {
        // make expressions for the parameters
        // val types = table._2.flatMap { case (_, function) => function.params }.toList
        var symbolTable = st

        var loadParams: List[Stmt.Stmt[Raw]] = List()
        var newTable: (Map[Ident, Variable], Map[Ident, Symbol.Function]) = symbolTable.table

        currentFuncParams.zip(es).foreach { case (p,e) =>
            val v = varGen()
            newTable = newTable + (v -> Symbol.Variable(p.t))
            symbolTable = symbolTable <+> Stmt.Declare(p.t, v, e)(0,0)
            loadParams = loadParams :+ Stmt.Asgn(Expr.Identifier(p.ident)(0,0), Expr.Identifier(v)(0,0))
        }

        loadParams.foreach(a => symbolTable = symbolTable <+> a)
        symbolTable = symbolTable <+> Stmt.Continue((0,0))

        SymbolTabled(symbolTable.stmts, newTable)
    }
    
    var varGencounter = 0
    private def varGen(): Ident = {
        varGencounter += 1
        Ident(s"__tailRec$varGencounter")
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
