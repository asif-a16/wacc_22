package wacc.frontend

import wacc.error.{Errorable, Errors}
import wacc.frontend.ast._
import wacc.frontend.ast.Stmt
import wacc.frontend.ast.SymbolTabled
import wacc.error.WaccError._


object typechecking {
    def typecheck(ast: Errorable[AST]): Errorable[AST] = {
        val stmts = ast.t.stmts
        checkStmts(stmts)(ast.errors)
        ast
    }

    def checkStmts(stmts: SymbolTabled)(implicit errors: Errors) = {
        stmts.stmts.foreach(checkStmt(_, stmts.scope, errors))
    }

    def checkStmt(stmt: Stmt[SymbolTabled], tbl: SymbolTable, es: Errors): Unit = {
    def checkStmt(stmt: Stmt[SymbolTabled], tbl: SymbolTable, es: Errors): Unit = {
        implicit val errors = es
        implicit val symbolTable = tbl
        stmt match {
            case Stmt.Skip => () // Skip can't have semantic errors
            case Stmt.Asgn(l: Expr, r: Expr) =>
                val lt = getLValueType(l)
                assertType(r, lt)
            
            case Stmt.While(e, stmt) => assertType(e, Type.TBool)
            case Stmt.Exit(c) => assertType(c, Type.TInt)
            case Stmt.If(e, b1, b2) => 
                assertType(e, Type.TBool)
                b1.stmts.foreach(checkStmt(_, b1.scope, es))
                b2.stmts.foreach(checkStmt(_, b2.scope, es))
            case Stmt.Begin(b) => b.stmts.foreach(checkStmt(_, b.scope, es))


            // case Stmt.Read(_) => ???
            // case Stmt.Free(_) => ???
            // case Stmt.Return(_) => ???
            // case Stmt.Print(_) => ???
            // case Stmt.Println(_) => ???

            case _ => ()
    }
}

    def getLValueType(e: Expr)(implicit errors: Errors, tbl: SymbolTable): Type = e match {
        case Expr.Identifier(ident: Ident) => tbl.get(ident) match {
            case Some(t) => t.ty
            case None => {
                errors += UndeclaredError(e.pos, None, s"Variable $ident has not been declared in this scope")
                Type.TUnknown
            }
        }
        case Expr.ArrayElem(ident: Ident, exprs: List[Expr]) => tbl.get(ident) match {
            case Some(t) => reduceArrayType(t.ty, exprs.size)
            case None => {
                errors += UndeclaredError(e.pos, None, s"Array $ident has not been declared in this scope")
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
        if (!isPairType(t)) {
            errors += TypeError(e.pos, None, s"Expected pair type but got $t")
        }
        case Expr.Add(e1: Expr, e2: Expr) => {
            if (t != Type.TInt)
                errors += TypeError(e.pos, None, s"Expected int type but got $t")
            assertType(e1, Type.TInt)
            assertType(e2, Type.TInt)
        }
        case Expr.And(e1: Expr, e2: Expr) => {
            assertType(e1, Type.TBool)
            assertType(e2, Type.TBool)
        }
        case Expr.Or(e1: Expr, e2: Expr) => {
            assertType(e1, Type.TBool)
            assertType(e2, Type.TBool)
        }
        case Expr.Mul(e1: Expr, e2: Expr) => {
            if (t != Type.TInt)
                errors += TypeError(e.pos, None, s"Expected int type but got $t")
            assertType(e1, Type.TInt)
            assertType(e2, Type.TInt)
        }
        case Expr.Div(e1: Expr, e2: Expr) => {
            if (t != Type.TInt)
                errors += TypeError(e.pos, None, s"Expected int type but got $t")
            assertType(e1, Type.TInt)
            assertType(e2, Type.TInt)
        }
        case Expr.Mod(e1: Expr, e2: Expr) => {
            if (t != Type.TInt)
                errors += TypeError(e.pos, None, s"Expected int type but got $t")
            assertType(e1, Type.TInt)
            assertType(e2, Type.TInt)
        }
        case Expr.Sub(e1: Expr, e2: Expr) => {
            if (t != Type.TInt)
                errors += TypeError(e.pos, None, s"Expected int type but got $t")
            assertType(e1, Type.TInt)
            assertType(e2, Type.TInt)
        }
        case Expr.Greater(e1: Expr, e2: Expr) => {
            assertType(e1, Type.TInt)
            assertType(e2, Type.TInt)
            if (t !~ Type.TBool) {
                errors += TypeError(e.pos, None, s"Expected $t but got ${Type.TBool}")
            }
        }
        case Expr.GreaterEq(e1: Expr, e2: Expr) => {
            assertType(e1, Type.TInt)
            assertType(e2, Type.TInt)
            if (t !~ Type.TBool) {
                errors += TypeError(e.pos, None, s"Expected $t but got ${Type.TBool}")
            }
        }
        case Expr.Less(e1: Expr, e2: Expr) => {
            assertType(e1, Type.TInt)
            assertType(e2, Type.TInt)
            if (t !~ Type.TBool) {
                errors += TypeError(e.pos, None, s"Expected $t but got ${Type.TBool}")
            }
        }
        case Expr.LessEq(e1: Expr, e2: Expr) => {
            assertType(e1, Type.TInt)
            assertType(e2, Type.TInt)
            if (t !~ Type.TBool) {
                errors += TypeError(e.pos, None, s"Expected $t but got ${Type.TBool}")
            }
        }
        case Expr.Eq(e1: Expr, e2: Expr) => {
            val t1 = getExprType(e1)
            assertType(e2, t1)
            if (t !~ Type.TBool) {
                errors += TypeError(e.pos, None, s"Expected $t but got ${Type.TBool}")
            }
        }
        case Expr.Neq(e1: Expr, e2: Expr) => {
            val t1 = getExprType(e1)
            assertType(e2, t1)
            if (t !~ Type.TBool) {
                errors += TypeError(e.pos, None, s"Expected $t but got ${Type.TBool}")
            }
        }
        case Expr.Not(e1) => {
            assertType(e1, Type.TBool)
            if (t !~ Type.TBool) {
                errors += TypeError(e.pos, None, s"Expected $t but got ${Type.TBool}")
            }
        }
        case Expr.Neg(e1) => {
            assertType(e1, Type.TInt)
            if (t !~ Type.TInt) {
                errors += TypeError(e.pos, None, s"Expected $t but got ${Type.TInt}")
            }
        }
        case Expr.Len(e1) => {
            if (!isArray(getExprType(e1))) {
                errors += TypeError(e.pos, None, "Expected array type")
            }
            if (t !~ Type.TInt) {
                errors += TypeError(e.pos, None, s"Expected $t but got ${Type.TInt}")
            }
        }
        case Expr.Ord(e1) => {
            assertType(e1, Type.TChar)
            if (t !~ Type.TInt) {
                errors += TypeError(e.pos, None, s"Expected $t but got ${Type.TInt}")
            }
        }
        case Expr.Chr(e1) => {
            assertType(e1, Type.TInt)
            if (t !~ Type.TChar) {
                errors += TypeError(e.pos, None, s"Expected $t but got ${Type.TChar}")
            }
        }
        case Expr.IntLiteral(_) if t !~ Type.TInt =>
            errors += TypeError(e.pos, None, s"Expected $t but got ${Type.TInt}")
        case Expr.BoolLiteral(_) if t !~ Type.TBool =>
            errors += TypeError(e.pos, None, s"Expected $t but got ${Type.TBool}")
        case Expr.CharLiteral(_) if t !~ Type.TChar =>
            errors += TypeError(e.pos, None, s"Expected $t but got ${Type.TChar}")
        case Expr.StrLiteral(_) if !(t !~ Type.TString || t !~ Type.TArray(Type.TChar)) =>
            errors += TypeError(e.pos, None, s"Expected $t but got ${Type.TString}")
        case Expr.Identifier(ident) => {
            val actualType = getLValueType(e)
            if (actualType !~ t) {
                errors += TypeError(e.pos, None, s"Expected $t but got $actualType")
            }
        }
        case Expr.ArrayElem(ident, indices) => {
            val baseType = getLValueType(e)
            if (baseType !~ t) {
                errors += TypeError(e.pos, None, s"Expected $t but got $baseType")
            }
            indices.foreach(idx => assertType(idx, Type.TInt))
        }
        case Expr.ArrayLiter(es) => t match {
            case Type.TArray(inner: Type) => es.foreach(assertType(_, inner))
            case Type.TUnknown => 
            case _ => errors += TypeError(e.pos, None, s"Expected array type but got $t")
        }
        case Expr.NewPair(e1, e2) => {
            if (!isPairType(t)) {
                errors += TypeError(e.pos, None, s"Expected pair type but got $t")
            }
        }
        case Expr.Call(ident, args) => {
            // Function return type checking would be handled elsewhere
            if (getExprType(e) !~ t) {
                errors += TypeError(e.pos, None, s"Expected $t but got ${getExprType(e)}")
            }
        }
        // case Expr.Snd(e) => t match {
        //     case Type.TPair(pos) => 
        // }
        case _ => ()
    }

    private def isArray(t: Type): Boolean = t match {
        case Type.TArray(_) => true
        case _ => false
    }

    private def isPairType(t: Type): Boolean = t match {
        case Type.TPair(_, _) | Type.TErasedPair => true
        case _ => false
    }

    private def isStringOrCharArray(t: Type): Boolean = t match {
        case Type.TString => true
        case Type.TArray(Type.TChar) => true
        case _ => false
    }

    private def getExprType(e: Expr)(implicit errors: Errors, tbl: SymbolTable): Type = e match {
        case _: Expr.IntLiteral => Type.TInt
        case _: Expr.BoolLiteral => Type.TBool
        case _: Expr.CharLiteral => Type.TChar
        case _: Expr.StrLiteral => Type.TArray(Type.TChar) // Changed from TString to make it consistent
        case id: Expr.Identifier => getLValueType(id)
        case arr: Expr.ArrayElem => getLValueType(arr)
        case _ => Type.TUnknown  // Simplified - would need more complete implementation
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