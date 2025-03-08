package wacc.backend.optimise

import parsley.{Success, Failure, Result}
import wacc.error.{WaccError, Errors}
import wacc.frontend.ast.{AST, SymbolTabled, SymbolTable, Raw}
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

fst((1,x)) = 1
snd((x,2)) = 2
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
        case Asgn(l, r) => Asgn(l, fold(r))(stmt.pos).stbled
        case Read(e) => Read(fold(e))(stmt.pos).stbled
        case Free(e) => Free(fold(e))(stmt.pos).stbled
        case Return(e) => Return(fold(e))(stmt.pos).stbled
        case Print(e) => Print(fold(e))(stmt.pos).stbled
        case Println(e) => Println(fold(e))(stmt.pos).stbled
        case If(cond, lbranch, rbranch) => ???
        case While(cond, body) => ???
        case x => x
    }

    private[wacc] def fold(e: Expr)(using ctx: FoldCtx): Expr = e match {
        case e@Mul(l, r) => handleBinaryOp(l, r, _ * _, e) {
            case (Some(0), _, _) => IntLiteral(0)
            case (Some(1), _, unknown) => unknown
            case _ => e
        }
        
        case e@Div(l, r) => handleBinaryOp(l, r, _ / _, e) {
            case (Some(0), true, _) => {
                // TODO DivBy0 error
                e
            }
            case (Some(0), false, _) => IntLiteral(0)
            case (Some(1), true, unknown) => unknown
            case _ => e
        }
        
        case e@Mod(n, b) => handleBinaryOp(n, b, _ % _, e) {
            case (Some(0), _, _) => IntLiteral(0) // 0%x = 0
            case (_, true, _) if b match {
                case IntLiteral(0) => true
                case _ => false
            } => {
                // TODO DivBy0 error
                e
            }
            case (_, true, _) if b match {
                case IntLiteral(1) => true
                case _ => false
            } => IntLiteral(0)
            case _ => e
        }
        
        case e@Add(l, r) => handleBinaryOp(l, r, _ + _, e) {
            case (Some(0), _, unknown) => unknown
            case _ => e
        }
        
        case e@Sub(l, r) => handleBinaryOp(l, r, _ - _, e) {
            case (_, true, _) if r match {
                case IntLiteral(0) => true
                case _ => false
            } => l  // x - 0 = x
            case (Some(0), false, unknown) => Neg(unknown)  // 0 - x = -x
            case _ => e
        }
        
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

    /**
     * Helper for handling binary operations with constant folding
     * @param left The left expression
     * @param right The right expression
     * @param op The binary operation to apply if both values are known
     * @param original The original expression (for fallback)
     * @param specialCases Function to handle special cases based on (knownValue, isRightKnown, unknownExpr)
     */
    private def handleBinaryOp(
        left: Expr, 
        right: Expr, 
        op: (Int, Int) => Int,
        original: Expr
    )(specialCases: (Option[Int], Boolean, Expr) => Expr): Expr = {
        val (lVal, rVal) = getNumVals(left, right)
        val (lKnown, rKnown) = (lVal.isDefined, rVal.isDefined)
        
        if (lKnown && rKnown) {
            IntLiteral(op(lVal.get, rVal.get))
        } else if (!lKnown && !rKnown) {
            original
        } else {
            val (knownVal, isRightKnown, unknownExpr) = 
                if (lKnown) (lVal, false, right)
                else (rVal, true, left)
            
            specialCases(knownVal, isRightKnown, unknownExpr)
        }
    }

        /* 
        Stmt[Raw] -> Stmt[SymbolTabled] because of type weirdness
        */
        extension (stmt: Stmt[Raw])
            def stbled = stmt.asInstanceOf[Stmt[SymbolTabled]]
        
        /* 
        Returns l and r, but if their value is known, then Some(x: Int)
        Otherwise, None
        */
        def getNumVals(l: Expr, r: Expr): (Option[Int], Option[Int]) = (
            l match {
                case IntLiteral(x) => Some(x)
                case _                  => None
            },
            r match {
                case IntLiteral(y) => Some(y)
                case _                  => None
            }
        )
    }