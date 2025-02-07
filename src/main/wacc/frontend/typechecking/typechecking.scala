package wacc.frontend

import wacc.frontend.ast._
import wacc.frontend.ast.Type._
import wacc.frontend.ast.Stmt
import wacc.frontend.ast.SymbolTabled

import wacc.error._
import wacc.error.WaccError._
import wacc.error.TypeError
import wacc.error.ScopeError
import wacc.error.FunctionCallError

object typechecking {
  case class TypecheckContext(
      errors: Errors,
      tbl: SymbolTable,
      ret: Option[Type] = None
  )

  def typecheck(err: ErrorContext)(ast: Errorable[AST]): Errorable[AST] = {
    implicit val errCtx: ErrorContext = err
    ast.t.funcs.map(f =>
      checkStmts(f.stmts)(
        TypecheckContext(ast.errors, f.stmts.scope, Some(f.t))
      )
    )
    checkStmts(ast.t.stmts)(TypecheckContext(ast.errors, ast.t.stmts.scope))
    ast
  }

  def checkStmts(
      stmts: SymbolTabled
  )(implicit ctx: TypecheckContext, err: ErrorContext) = {
    val newCtx = TypecheckContext(ctx.errors, stmts.scope, ctx.ret)
    stmts.stmts.foreach(checkStmt(_, newCtx))
  }

  def checkStmt(
      stmt: Stmt[SymbolTabled],
      context: TypecheckContext
  )(implicit err: ErrorContext): Unit = {
    implicit val ctx = context
    stmt match {
      case Stmt.Skip => () // Skip can't have semantic errors
      case Stmt.Asgn(l: Expr, r: Expr) =>
        var lt = getExprType(l)
        val rt = getExprType(r)

        // Check for erased pair swapping
        if (lt == TErased) {
          if (rt == TErased) {
            ctx.errors ++= TypeError.special(
              r.pos,
              "attempting to exchange values between pairs of unknown types",
              "pair exchange is only legal when the type of at least one of the sides is known or specified"
            )
            return
          }
          lt = TUnknown(lt.pos)
        }

        // Check for string array assignment
        l match {
          case Expr.ArrayElem(a, _) =>
            if (getExprType(Expr.Identifier(a)) ~~> TString()) {
              ctx.errors ++= TypeError.basic(
                l.pos,
                "array",
                TString()
              )
              return
            }
          case _ =>
        }
        assertType(r, lt)
      case Stmt.Begin(stmts) => checkStmts(stmts)
      case Stmt.Declare(t: Type, _, e: Expr) =>
        assertType(e, t)
      case Stmt.Exit(e)       => assertType(e, TInt())
      case Stmt.Free(e: Expr) => assertType(e, TFreeable)
      case Stmt.If(e, stmts1, stmts2) =>
        assertType(e, TBool())
        checkStmts(stmts1)
        checkStmts(stmts2)
      case Stmt.Print(e: Expr)   => assertType(e, TUnknown())
      case Stmt.Println(e: Expr) => assertType(e, TUnknown())
      case Stmt.Read(e: Expr) =>
        val t = getExprType(e)
        if (t == TErased) {
          ctx.errors ++= TypeError.special(
            e.pos,
            "attempting to read from an unknown type",
            e match {
              case Expr.Fst(Expr.Fst(_)) | Expr.Fst(Expr.Snd(_)) |
                  Expr.Snd(Expr.Fst(_)) | Expr.Snd(Expr.Snd(_)) =>
                "reading from a nested pair extraction is not legal due to pair erasure"
              case _ => ""
            }
          )
          return
        }
        if (t !~> TInt() && t !~> TChar()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            "int or char",
            t
          )
        }
      case Stmt.Return(e: Expr) =>
        ctx.ret match {
          case Some(f) => assertType(e, f)
          case None =>
            ctx.errors += IllegalReturn(
              e.pos,
              None,
              "Return statement outside of function"
            )
        }
      case Stmt.While(e, stmts) =>
        assertType(e, TBool())
        checkStmts(stmts)
    }
  }

  def getFunctionType(
      ident: Ident
  )(implicit
      ctx: TypecheckContext,
      err: ErrorContext
  ): Option[Symbol.Function] = {
    ctx.tbl._2.get(ident) match {
      case Some(x @ Symbol.Function(_, _)) => Some(x)
      case _ =>
        ctx.errors ++= ScopeError.func(ident)
        None
    }
  }

  def assertType(e: Expr, t: Type)(implicit
      ctx: TypecheckContext,
      err: ErrorContext
  ): Unit =
    e match {
      case Expr.PairLiteral(_) =>
        if (t !~> TPair(TUnknown(), TUnknown())) {
          ctx.errors ++= TypeError.basic(e.pos, t, "pair")
        }
      case Expr.Add(e1: Expr, e2: Expr) => {
        if (t !~> TInt())
          ctx.errors ++= TypeError.basic(e.pos, t, "int")
        assertType(e1, TInt())
        assertType(e2, TInt())
      }
      case Expr.And(e1: Expr, e2: Expr) => {
        if (t !~> TBool())
          ctx.errors ++= TypeError.basic(e.pos, t, "bool")
        assertType(e1, TBool())
        assertType(e2, TBool())
      }
      case Expr.Or(e1: Expr, e2: Expr) => {
        if (t !~> TBool())
          ctx.errors ++= TypeError.basic(e.pos, t, "bool")
        assertType(e1, TBool())
        assertType(e2, TBool())
      }
      case Expr.Mul(e1: Expr, e2: Expr) => {
        if (t !~> TInt())
          ctx.errors ++= TypeError.basic(e.pos, t, "int")
        assertType(e1, TInt())
        assertType(e2, TInt())
      }
      case Expr.Div(e1: Expr, e2: Expr) => {
        if (t !~> TInt())
          ctx.errors ++= TypeError.basic(e.pos, t, "int")
        assertType(e1, TInt())
        assertType(e2, TInt())
      }
      case Expr.Mod(e1: Expr, e2: Expr) => {
        if (t !~> TInt())
          ctx.errors ++= TypeError.basic(e.pos, t, "int")
        assertType(e1, TInt())
        assertType(e2, TInt())
      }
      case Expr.Sub(e1: Expr, e2: Expr) => {
        if (t !~> TInt())
          ctx.errors ++= TypeError.basic(e.pos, t, "int")
        assertType(e1, TInt())
        assertType(e2, TInt())
      }
      case Expr.Greater(e1: Expr, e2: Expr) => {
        val t1 = getExprType(e1)
        if (t1 !~> TInt() && t1 !~> TChar()) {
          ctx.errors ++= TypeError.basic(
            e1.pos,
            "int or char",
            t1
          )
        }
        val t2 = getExprType(e2)
        if (t2 !~> TInt() && t2 !~> TChar()) {
          ctx.errors ++= TypeError.basic(
            e2.pos,
            "int or char",
            t2
          )
        }
        assertType(e2, t1)
        if (t !~> TBool()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            TBool()
          )
        }
      }
      case Expr.GreaterEq(e1: Expr, e2: Expr) => {
        val t1 = getExprType(e1)
        if (t1 !~> TInt() && t1 !~> TChar()) {
          ctx.errors ++= TypeError.basic(
            e1.pos,
            "int or char",
            t1
          )
        }
        val t2 = getExprType(e2)
        if (t2 !~> TInt() && t2 !~> TChar()) {
          ctx.errors ++= TypeError.basic(
            e2.pos,
            "int or char",
            t2
          )
        }
        assertType(e2, t1)
        if (t !~> TBool()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            TBool()
          )
        }
      }
      case Expr.Less(e1: Expr, e2: Expr) => {
        val t1 = getExprType(e1)
        if (t1 !~> TInt() && t1 !~> TChar()) {
          ctx.errors ++= TypeError.basic(
            e1.pos,
            "int or char",
            t1
          )
        }
        val t2 = getExprType(e2)
        if (t2 !~> TInt() && t2 !~> TChar()) {
          ctx.errors ++= TypeError.basic(
            e2.pos,
            "int or char",
            t2
          )
        }
        assertType(e2, t1)
        if (t !~> TBool()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            TBool()
          )
        }
      }
      case Expr.LessEq(e1: Expr, e2: Expr) => {
        val t1 = getExprType(e1)
        if (t1 !~> TInt() && t1 !~> TChar()) {
          ctx.errors ++= TypeError.basic(
            e1.pos,
            "int or char",
            t1
          )
        }
        val t2 = getExprType(e2)
        if (t2 !~> TInt() && t2 !~> TChar()) {
          ctx.errors ++= TypeError.basic(
            e2.pos,
            "int or char",
            t2
          )
        }
        assertType(e2, t1)
        if (t !~> TBool()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            TBool()
          )
        }
      }
      case Expr.Eq(e1: Expr, e2: Expr) => {
        val t1 = getExprType(e1)
        assertType(e2, t1)
        if (t !~> TBool()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            TBool()
          )
        }
      }
      case Expr.Neq(e1: Expr, e2: Expr) => {
        val t1 = getExprType(e1)
        assertType(e2, t1)
        if (t !~> TBool()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            TBool()
          )
        }
      }
      case Expr.Not(e1) => {
        assertType(e1, TBool())
        if (t !~> TBool()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            TBool()
          )
        }
      }
      case Expr.Neg(e1) => {
        assertType(e1, TInt())
        if (t !~> TInt()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            TInt()
          )
        }
      }
      case Expr.Len(e1) => {
        val t1 = getExprType(e1)
        if (t1 !~> TArray(TUnknown())) {
          ctx.errors ++= TypeError.basic(e.pos, "array", t1)
        }
        if (t !~> TInt()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            TInt()
          )
        }
      }
      case Expr.Ord(e1) => {
        assertType(e1, TChar())
        if (t !~> TInt()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            TInt()
          )
        }
      }
      case Expr.Chr(e1) => {
        assertType(e1, TInt())
        if (t !~> TChar()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            TChar()
          )
        }
      }
      case Expr.IntLiteral(_) if t !~> TInt() =>
        ctx.errors ++= TypeError.basic(
          e.pos,
          t,
          TInt()
        )
      case Expr.BoolLiteral(_) if t !~> TBool() =>
        ctx.errors ++= TypeError.basic(
          e.pos,
          t,
          TBool()
        )
      case Expr.CharLiteral(_) if t !~> TChar() =>
        ctx.errors ++= TypeError.basic(
          e.pos,
          t,
          TChar()
        )
      case Expr.StrLiteral(_) if (t !~> TString()) =>
        ctx.errors ++= TypeError.basic(
          e.pos,
          t,
          TString()
        )
      case Expr.Identifier(ident) => {
        val actualType = getExprType(e)
        if (
          actualType !~> t && !(t ~~> TString() && actualType ~~> TArray(
            TChar()
          ))
        ) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            actualType
          )
        }
      }
      case Expr.ArrayElem(ident, indices) => {
        val arrayType = ctx.tbl._1.get(ident) match {
          case Some(t) => t.ty
          case None => {
            ctx.errors ++= ScopeError.basic(ident)
            TUnknown(e.pos)
          }
        }
        if (arrayType !~> TArray(TUnknown())) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            "array",
            arrayType
          )
          return
        }
        indices.foreach(idx => { assertType(idx, TInt()) })
        val resultantType = reduceArrayType(arrayType, indices.size)
        if (resultantType !~> t) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            resultantType
          )
        }
      }
      case Expr.ArrayLiter(es) =>
        t match {
          case TArray(inner: Type) => es.foreach(assertType(_, inner))
          case TString(_)          => es.foreach(assertType(_, TChar()))
          case TUnknown(_)         =>
          case _ =>
            ctx.errors ++= TypeError.basic(
              e.pos,
              "array",
              t
            )
        }
      case Expr.NewPair(e1, e2) => {
        val lt = getExprType(e1)
        val rt = getExprType(e2)
        if (t !~> TPair(lt, rt)) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            (TPair(lt, rt): Type)
          )
        }
      }
      case Expr.Call(ident, args) =>
        getFunctionType(ident) match {
          case Some(Symbol.Function(tFunc, tArgs)) =>
            if (t !~> tFunc) {
              ctx.errors ++= TypeError.basic(
                e.pos,
                t,
                tFunc
              )
            }
            if (args.size != tArgs.size) {
              ctx.errors ++= FunctionCallError.argCount(
                e.pos,
                ident,
                args.size,
                tArgs.size
              )
            }
            args.zip(tArgs).foreach { case (arg, tArg) =>
              assertType(arg, tArg)
            }
          case None =>
        }
      case _ =>
    }

  def getExprType(
      e: Expr
  )(implicit ctx: TypecheckContext, err: ErrorContext): Type =
    e match {
      case _: Expr.IntLiteral  => TInt()
      case _: Expr.BoolLiteral => TBool()
      case _: Expr.CharLiteral => TChar()
      case _: Expr.StrLiteral  => TArray(TChar())
      case Expr.Identifier(ident: Ident) =>
        ctx.tbl._1.get(ident) match {
          case Some(Symbol.Variable(t)) => t
          case None => {
            ctx.errors ++= ScopeError.advanced(ident, ctx.tbl)
            TUnknown(e.pos)
          }
        }
      case Expr.ArrayElem(ident: Ident, exprs: List[Expr]) =>
        ctx.tbl._1.get(ident) match {
          case Some(t) => reduceArrayType(t.ty, exprs.size)
          case None => {
            ctx.errors ++= ScopeError.basic(ident)
            TUnknown(e.pos)
          }
        }
      case Expr.Fst(e: Expr) =>
        getExprType(e) match {
          case t @ TPair(x, _) => x
          case TErasedPair     => TErased
          case x => {
            ctx.errors ++= TypeError.basic(e.pos, "pair", x)
            TUnknown(e.pos)
          }
        }
      case Expr.Snd(e: Expr) =>
        getExprType(e) match {
          case t @ TPair(_, y) => y
          case TErasedPair     => TErased
          case x => {
            ctx.errors ++= TypeError.basic(e.pos, "pair", x)
            TUnknown(e.pos)
          }
        }
      case _ => TUnknown(e.pos)
    }

  def reduceArrayType(t: Type, i: Int)(implicit
      ctx: TypecheckContext,
      err: ErrorContext
  ): Type = {
    if (i == 0) return t
    t match {
      case TArray(newT) => reduceArrayType(newT, i - 1)
      case TString(pos) => reduceArrayType(TChar(pos), i - 1)
      case x =>
        ctx.errors ++= TypeError.basic(t.pos, s"${i + 1}-dimensional array", x)
        TUnknown(t.pos)
    }
  }
}
