package wacc.backend.optimise

import parsley.{Success, Failure, Result}
import wacc.error.{WaccError, Errors, ErrorContext, Errorable}
import wacc.frontend.ast.{AST, Program, SymbolTabled}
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
    class FoldCtx(val errors: Errors)

    def fold(ast: AST): Result[List[WaccError], AST] = {
        given ctx: FoldCtx = FoldCtx(List.newBuilder[WaccError])
        val newStmts = ast.stmts.stmts.map(fold_stmt)
        val errors = ctx.errors.result()
        return if (errors.size > 0) Failure(errors) else Success(ast) 
    }

    private def fold_stmt(stmt: Stmt[SymbolTabled])(using ctx: FoldCtx): Stmt[SymbolTabled] = stmt match {
        case Declare(_, _, rv) => {
            // We want to fold the rvalue
            ???
        }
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

    private def fold(e: Expr): Expr = ???
}