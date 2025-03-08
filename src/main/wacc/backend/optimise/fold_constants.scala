package wacc.backend.optimise

import parsley.{Success, Failure, Result}
import wacc.error.{WaccError, Errors, ErrorContext, Errorable}
import wacc.frontend.ast.{AST, Program, SymbolTabled, SymbolTable, Raw}
import wacc.frontend.ast.Expr._
import wacc.frontend.ast.Stmt._


/*
The things we can fold are listed below, in order of decreasing precedence
!:
    (!false) -> true
    !!x -> x
-:
    (--x) -> x
    parser takes care of literals for us
len:
    Already handled for us after semantic analysis
ord:
    ""
chr:
    ""
*:
    4*5 -> 20
    1*x -> x
    0*x -> 0
    (a/x)*b -> (a*b)/x
    a*(b/x) -> (a*b)/x
%:
    5%2 -> 1
    x%1 -> 0
    x%x -> 0 (why would anybody do this -_-)
    x%0 -> ERROR
/:
    x/0 -> ERROR
    x/1 -> x
    24/6 -> 4
    (a*x)/b -> (a/b)*x with a,b known
    a/(b*x) -> (a/b)/x
+:
    x+0 -> x
    3+4 -> 7
    (x+2)+(3) -> (x+5)
-:
    Same as above
>:
    x>x -> false
    x>(x+1) -> false
    (x+1)>x -> true
    (x*x)>x -> true (how...)
>=:
    x>=x -> true
<, <= - see above
==:
    x == x -> true
    1 == 2 -> false
    x == (x+1) -> false
!= - see above
&&:
    true && x -> x
    false && x -> false
    x && x -> x
    x && (!x) -> true
||:
    true || x -> true
    false || x -> x
    x || x -> x
    x || (!x) -> true
*/

// STRATEGY: Perform repeated folds until no changes occur

object Constants {
    class FoldCtx(val errors: Errors, var tbl: SymbolTable)

    def fold(ast: AST): Result[List[WaccError], AST] = {
        given ctx: FoldCtx = FoldCtx(List.newBuilder[WaccError], ast.stmts.table)
        val newStmts = ast.stmts.stmts.foreach(fold_stmt)
        val errors = ctx.errors.result()
        return if (errors.size > 0) Failure(errors) else Success(ast) 
    }

    private def fold_stmt(stmt: Stmt[SymbolTabled])(using ctx: FoldCtx): Stmt[SymbolTabled] = stmt match {
        case Declare(t, id, rv) => Declare(t, id, fold(rv))(stmt.pos).stbled
        case Asgn(_, _) => ???
        case Read(_) => ???
        case Free(_) => ???
        case Return(_) => ???
        case Print(_) => ???
        case Println(_) => ???
        case If(_, _, _) => ???
        case While(_, _) => ???
        case x => x
    }

    private def fold(e: Expr)(using ctx: FoldCtx): Expr = e match {
        case Mul(_, _) => ???
        case Div(_, _) => ???
        case Mod(_, _) => ???
        case Add(_, _) => ???
        case Sub(_, _) => ???
        case And(_, _) => ???
        case Or(_, _) => ???
        case Greater(_, _) => ???
        case GreaterEq(_, _) => ???
        case Less(_, _) => ???
        case LessEq(_, _) => ???
        case Eq(_, _) => ???
        case Neq(_, _) => ???
        case Not(_) => ???
        case Neg(_) => ???
        case Len(_) => ???
        case Ord(_) => ???
        case Chr(_) => ???
        case _: Literal => ???
        case Identifier(_) => ???
        case PairLiteral(_) => ???
        case ArrayElem(_, _) => ???
        case Fst(_) => ???
        case Snd(_) => ???
        case ArrayLiter(_) => ???
        case NewPair(_, _) => ???
        case Call(_, _) => ???
    }

    /* 
    Stmt[Raw] -> Stmt[SymbolTabled] because of type weirdness
     */
    extension (stmt: Stmt[Raw])
        def stbled = stmt.asInstanceOf[Stmt[SymbolTabled]]
}