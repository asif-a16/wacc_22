package wacc.frontend

import wacc.error.{Errorable, Errors}
import wacc.frontend.ast._
import wacc.frontend.ast.Stmt
import wacc.frontend.ast.SymbolTabled
import wacc.error.WaccError._
import wacc.error.errorBuilder



object typechecking {
    def typecheck(ast: Errorable[AST]): Errorable[AST] = ???

    def checkStmt(stmt: Stmt[SymbolTabled], tbl: SymbolTable, es: Errors) = {
        implicit val errors = es
        implicit val symbolTable = tbl
        stmt match {
        case Stmt.Asgn(l: Expr, r: Expr) => {
            val lt = getLValueType(l)
            assertType(r, lt)
        }

        case _ => ()
    }
}

    def getLValueType(e: Expr)(implicit errors: Errors, tbl: SymbolTable): Type = e match {
        case Expr.Identifier(ident: Ident) => tbl.get(ident) match {
            case Some(t) => t.ty
            case None => {
                errors += CompilerError(e.pos, None, s"Could not find symbol $ident")
                Type.TUnknown
            }
        }
        case Expr.ArrayElem(ident: Ident, exprs: List[Expr]) => tbl.get(ident) match {
            case Some(t) => reduceArrayType(t.ty, exprs.size)
            case None => {
                errors += CompilerError(e.pos, None, s"Could not find symbol $ident")
                Type.TUnknown
            }
        }
        case Expr.Fst(e: Expr) => getLValueType(e) match {
            case t@Type.TPair(x, _) => x
            case Type.TErasedPair => Type.TUnknown
            case _ => {
                errors += TypeError(e.pos, None, "Expected to be a pair")
                Type.TUnknown
            }
        }
        case Expr.Snd(e: Expr) => getLValueType(e) match {
            case t@Type.TPair(_, y) => y
            case Type.TErasedPair => Type.TUnknown
            case _ => {
                errors += TypeError(e.pos, None, "Expected to be a pair")
                Type.TUnknown
            }
        }
    }


    def assertType(e: Expr, t: Type)(implicit errors: Errors, tbl: SymbolTable): Unit = e match {
        case Expr.PairLiteral =>
            if(t != Type.TErasedPair) {
                errors += TypeError(e.pos, None, s"Expected ${Type.TErasedPair} but got $t")
            }
        case Expr.Add(e1: Expr, e2: Expr) => {
            assertType(e1, Type.TInt)
            assertType(e2, Type.TInt)

        }
    }

    def reduceArrayType(t: Type, i: Int)(implicit errors: Errors): Type = {
        if (i == 0) return t
        t match {
            case Type.TArray(newT) => reduceArrayType(newT, i-1)
            case _ =>
                errors += TypeError(t.pos, None, "idk")
                Type.TUnknown
        }
    }
}