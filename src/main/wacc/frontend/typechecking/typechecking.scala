package wacc.frontend

import wacc.frontend.ast._
import wacc.frontend.ast.Stmt
import wacc.frontend.ast.SymbolTabled

import wacc.error._
import wacc.error.WaccError._
import wacc.error.TypeError
import wacc.error.ScopeError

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

  def checkStmts(stmts: SymbolTabled)(implicit ctx: TypecheckContext, err: ErrorContext) = {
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
        if (lt == Type.TErased) {
          if (rt == Type.TErased) {
            ctx.errors ++= TypeError.special(
              r.pos,
              "attempting to exchange values between pairs of unknown types",
              "pair exchange is only legal when the type of at least one of the sides is known or specified"
            )
            return
          }
          lt = Type.TUnknown(lt.pos)
        }

        // Check for string array assignment
        l match {
          case Expr.ArrayElem(a, _) =>
            if (getExprType(Expr.Identifier(a)) ~~> Type.TString()) {
              ctx.errors += AssignmentError(
                l.pos,
                None,
                "Attempted to mutate string"
              )
              return
            }
          case _ =>
        }
        assertType(r, lt)
      case Stmt.Begin(stmts) => checkStmts(stmts)
      case Stmt.Declare(t: Type, _, e: Expr) =>
        assertType(e, t)
      case Stmt.Exit(e)       => assertType(e, Type.TInt())
      case Stmt.Free(e: Expr) => assertType(e, Type.TFreeable)
      case Stmt.If(e, stmts1, stmts2) =>
        assertType(e, Type.TBool())
        checkStmts(stmts1)
        checkStmts(stmts2)
      case Stmt.Print(e: Expr)   => assertType(e, Type.TUnknown())
      case Stmt.Println(e: Expr) => assertType(e, Type.TUnknown())
      case Stmt.Read(e: Expr) =>
        val t = getExprType(e)
        if (t == Type.TErased) {
          ctx.errors ++= TypeError.special(
            e.pos,
            "attempting to read from an unknown type",
            e match {
              case Expr.Fst(Expr.Fst(_)) |
                  Expr.Fst(Expr.Snd(_)) |
                  Expr.Snd(Expr.Fst(_)) |
                  Expr.Snd(Expr.Snd(_)) =>
                "reading from a nested pair extraction is not legal due to pair erasure"
              case _ => ""
            }
          )
          return
        }
        if (t !~> Type.TInt() && t !~> Type.TChar()) {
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
        assertType(e, Type.TBool())
        checkStmts(stmts)
    }
  }

  def getFunctionType(
      ident: Ident
  )(implicit ctx: TypecheckContext, err: ErrorContext): Option[Symbol.Function] = {
    ctx.tbl._2.get(ident) match {
      case Some(x @ Symbol.Function(_, _)) => Some(x)
      case _ =>
        ctx.errors ++= ScopeError.basic(ident)
        None
    }
  }

  def assertType(e: Expr, t: Type)(implicit ctx: TypecheckContext, err: ErrorContext): Unit =
    e match {
      case Expr.PairLiteral(_) =>
        if (t !~> Type.TPair(Type.TUnknown(), Type.TUnknown())) {
          ctx.errors ++= TypeError.basic(e.pos, t, "pair")
        }
      case Expr.Add(e1: Expr, e2: Expr) => {
        if (t !~> Type.TInt())
          ctx.errors ++= TypeError.basic(e.pos, t, "int")
        assertType(e1, Type.TInt())
        assertType(e2, Type.TInt())
      }
      case Expr.And(e1: Expr, e2: Expr) => {
        if (t !~> Type.TBool())
          ctx.errors ++= TypeError.basic(e.pos, t, "bool")
        assertType(e1, Type.TBool())
        assertType(e2, Type.TBool())
      }
      case Expr.Or(e1: Expr, e2: Expr) => {
        if (t !~> Type.TBool())
          ctx.errors ++= TypeError.basic(e.pos, t, "bool")
        assertType(e1, Type.TBool())
        assertType(e2, Type.TBool())
      }
      case Expr.Mul(e1: Expr, e2: Expr) => {
        if (t !~> Type.TInt())
          ctx.errors ++= TypeError.basic(e.pos, t, "int")
        assertType(e1, Type.TInt())
        assertType(e2, Type.TInt())
      }
      case Expr.Div(e1: Expr, e2: Expr) => {
        if (t !~> Type.TInt())
          ctx.errors ++= TypeError.basic(e.pos, t, "int")
        assertType(e1, Type.TInt())
        assertType(e2, Type.TInt())
      }
      case Expr.Mod(e1: Expr, e2: Expr) => {
        if (t !~> Type.TInt())
          ctx.errors ++= TypeError.basic(e.pos, t, "int")
        assertType(e1, Type.TInt())
        assertType(e2, Type.TInt())
      }
      case Expr.Sub(e1: Expr, e2: Expr) => {
        if (t !~> Type.TInt())
          ctx.errors ++= TypeError.basic(e.pos, t, "int")
        assertType(e1, Type.TInt())
        assertType(e2, Type.TInt())
      }
      case Expr.Greater(e1: Expr, e2: Expr) => {
        val t1 = getExprType(e1)
        if (t1 !~> Type.TInt() && t1 !~> Type.TChar()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            "int or char",
            t1
          )
        }
        assertType(e2, t1)
        if (t !~> Type.TBool()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            Type.TBool()
          )
        }
      }
      case Expr.GreaterEq(e1: Expr, e2: Expr) => {
        val t1 = getExprType(e1)
        if (t1 !~> Type.TInt() && t1 !~> Type.TChar()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            "int or char",
            t1
          )
        }
        assertType(e2, t1)
        if (t !~> Type.TBool()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            Type.TBool()
          )
        }
      }
      case Expr.Less(e1: Expr, e2: Expr) => {
        val t1 = getExprType(e1)
        if (t1 !~> Type.TInt() && t1 !~> Type.TChar()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            "int or char",
            t1
          )
        }
        assertType(e2, t1)
        if (t !~> Type.TBool()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            Type.TBool()
          )
        }
      }
      case Expr.LessEq(e1: Expr, e2: Expr) => {
        val t1 = getExprType(e1)
        if (t1 !~> Type.TInt() && t1 !~> Type.TChar()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            "int or char",
            t1
          )
        }
        assertType(e2, t1)
        if (t !~> Type.TBool()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            Type.TBool()
          )
        }
      }
      case Expr.Eq(e1: Expr, e2: Expr) => {
        val t1 = getExprType(e1)
        assertType(e2, t1)
        if (t !~> Type.TBool()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            Type.TBool()
          )
        }
      }
      case Expr.Neq(e1: Expr, e2: Expr) => {
        val t1 = getExprType(e1)
        assertType(e2, t1)
        if (t !~> Type.TBool()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            Type.TBool()
          )
        }
      }
      case Expr.Not(e1) => {
        assertType(e1, Type.TBool())
        if (t !~> Type.TBool()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            Type.TBool()
          )
        }
      }
      case Expr.Neg(e1) => {
        assertType(e1, Type.TInt())
        if (t !~> Type.TInt()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            Type.TInt()
          )
        }
      }
      case Expr.Len(e1) => {
        val t1 = getExprType(e1)
        if (t1 !~> Type.TArray(Type.TUnknown())) {
          ctx.errors ++= TypeError.basic(e.pos, "array", t1)
        }
        if (t !~> Type.TInt()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            Type.TInt()
          )
        }
      }
      case Expr.Ord(e1) => {
        assertType(e1, Type.TChar())
        if (t !~> Type.TInt()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            Type.TInt()
          )
        }
      }
      case Expr.Chr(e1) => {
        assertType(e1, Type.TInt())
        if (t !~> Type.TChar()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            Type.TChar()
          )
        }
      }
      case Expr.IntLiteral(_) if t !~> Type.TInt() =>
        ctx.errors ++= TypeError.basic(
          e.pos,
          t,
            Type.TInt()
        )
      case Expr.BoolLiteral(_) if t !~> Type.TBool() =>
        ctx.errors ++= TypeError.basic(
          e.pos,
          t,
            Type.TBool()
        )
      case Expr.CharLiteral(_) if t !~> Type.TChar() =>
        ctx.errors ++= TypeError.basic(
          e.pos,
          t,
          Type.TChar()
        )
      case Expr.StrLiteral(_)
          if (t !~> Type.TString()) =>
        ctx.errors ++= TypeError.basic(
          e.pos,
          t,
          Type.TString()
        )
      case Expr.Identifier(ident) => {
        val actualType = getExprType(e)
        if (actualType !~> t && !(t ~~> Type.TString() && actualType ~~> Type.TArray(Type.TChar()))) {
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
            Type.TUnknown(e.pos)
          }
        }
        if (arrayType !~> Type.TArray(Type.TUnknown())) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            "array",
            arrayType
          )
          return
        }
        indices.foreach(idx => { assertType(idx, Type.TInt()) })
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
          case Type.TArray(inner: Type) => es.foreach(assertType(_, inner))
          case Type.TString(_)          => es.foreach(assertType(_, Type.TChar()))
          case Type.TUnknown(_)         =>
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
        if (t !~> Type.TPair(lt, rt)) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            (Type.TPair(lt, rt): Type)
          )
        }
      }
      case Expr.Call(ident, args) =>
        getFunctionType(ident) match {
          case Some(Symbol.Function(tFunc, tArgs)) =>
            if (t !~> tFunc) {
              ctx.errors ++= TypeError.basic(
                e.pos,
                tFunc,
                t
              )
            }
            if (args.size != tArgs.size) {
              ctx.errors ++= TypeError.count(
                e.pos,
                tArgs.size,
                args.size
              )
            }
            args.zip(tArgs).foreach { case (arg, tArg) =>
              assertType(arg, tArg)
            }
          case None =>
        }
      case _ =>
    }

  def getExprType(e: Expr)(implicit ctx: TypecheckContext, err: ErrorContext): Type =
    e match {
      case _: Expr.IntLiteral  => Type.TInt()
      case _: Expr.BoolLiteral => Type.TBool()
      case _: Expr.CharLiteral => Type.TChar()
      case _: Expr.StrLiteral  => Type.TArray(Type.TChar())
      case Expr.Identifier(ident: Ident) =>
        ctx.tbl._1.get(ident) match {
          case Some(Symbol.Variable(t)) => t
          case None => {
            ctx.errors ++= ScopeError.advanced(ident, ctx.tbl)
            Type.TUnknown(e.pos)
          }
        }
      case Expr.ArrayElem(ident: Ident, exprs: List[Expr]) =>
        ctx.tbl._1.get(ident) match {
          case Some(t) => reduceArrayType(t.ty, exprs.size)
          case None => {
            ctx.errors ++= ScopeError.basic(ident)
            Type.TUnknown(e.pos)
          }
        }
      case Expr.Fst(e: Expr) =>
        getExprType(e) match {
          case t @ Type.TPair(x, _) => x
          case Type.TErasedPair     => Type.TErased
          case x => {
            ctx.errors ++= TypeError.basic(e.pos, "pair", x)
            Type.TUnknown(e.pos)
          }
        }
      case Expr.Snd(e: Expr) =>
        getExprType(e) match {
          case t @ Type.TPair(_, y) => y
          case Type.TErasedPair     => Type.TErased
          case x => {
            ctx.errors ++= TypeError.basic(e.pos, "pair", x)
            Type.TUnknown(e.pos)
          }
        }
      case _ => Type.TUnknown(e.pos)
    }

  def reduceArrayType(t: Type, i: Int)(implicit ctx: TypecheckContext, err: ErrorContext): Type = {
    if (i == 0) return t
    t match {
      case Type.TArray(newT) => reduceArrayType(newT, i - 1)
      case Type.TString(pos)      => reduceArrayType(Type.TChar(pos), i - 1)
      case x =>
        ctx.errors ++= TypeError.basic(t.pos, s"${i+1}-dimensional array", x)
        Type.TUnknown(t.pos)
    }
  }
}
