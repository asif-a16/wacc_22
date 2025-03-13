package wacc.frontend

import wacc.frontend.ast._
import wacc.frontend.ast.Type._
import wacc.frontend.ast.Stmt._
import wacc.frontend.ast.Expr._

import wacc.error._

object typechecking {

  /** Represents the context for type checking.
    * @param errors
    *   The list of errors.
    * @param tbl
    *   The symbol table.
    * @param ret
    *   The return type of the current function, if any.
    */
  case class TypeCtx(
      errors: Errors,
      tbl: SymbolTable,
      ret: Option[Type] = None
  ) {
    var loopCheck: Boolean = false
  }

  /** Type checks the given AST.
    * @param err
    *   The error context.
    * @param ast
    *   The AST to type check.
    * @return
    *   The type-checked AST.
    */
  def typecheck(ast: Errorable[AST])(using ErrorContext): Errorable[AST] = {
    ast.t.funcs.map(f =>
      checkStmts(f.stmts, TypeCtx(ast.errors, f.stmts.table, Some(f.t)))
    )
    checkStmts(ast.t.stmts, TypeCtx(ast.errors, ast.t.stmts.table))
    ast
  }

  /** Type checks the given list of statements.
    * @param stmts
    *   The list of statements to type check.
    * @param ctx
    *   The type context.
    * @param err
    *   The error context.
    */
  def checkStmts(
      stmts: SymbolTabled,
      ctx: TypeCtx
  )(using err: ErrorContext) = {
    stmts.stmts.foreach(checkStmt(_, TypeCtx(ctx.errors, stmts.table, ctx.ret)))
  }

  /** Type checks the given statement.
    * @param stmt
    *   The statement to type check.
    * @param context
    *   The type context.
    * @param err
    *   The error context.
    */
  def checkStmt(
      stmt: Stmt[SymbolTabled],
      ctx: TypeCtx
  )(using ErrorContext): Unit = {
    stmt match {
      // Skip statement has no semantic errors
      case Stmt.Skip => ()

      // Assignment statement: check that the right-hand side expression has the same type as the left-hand side expression
      case Stmt.Asgn(l: Expr, r: Expr) =>
        var lt = getExprType(l, ctx)
        val rt = getExprType(r, ctx)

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
            if (getExprType(Expr.Identifier(a), ctx) ~~> TString()) {
              ctx.errors ++= TypeError.basic(
                l.pos,
                "array",
                TString()
              )
              return
            }
          case _ =>
        }
        assertType(r, lt, ctx)

      // Begin statement: type check the list of statements within the begin-end block
      case Stmt.Begin(stmts) => checkStmts(stmts, ctx)

      // Declare statement: check that the expression being assigned to the variable has the same type as the variable
      case Stmt.Declare(t: Type, _, e: Expr) =>
        assertType(e, t, ctx)

      // Exit statement: check that the expression being passed to the exit statement is of type TInt
      case Stmt.Exit(e) => assertType(e, TInt(), ctx)

      // Free statement: check that the expression being freed is of a freeable type (array or pair)
      case Stmt.Free(e: Expr) => assertType(e, TFreeable, ctx)

      // If statement: check that the condition expression is of type TBool, and type check the then and else branches
      case Stmt.If(e, stmts1, stmts2) =>
        assertType(e, TBool(), ctx)
        checkStmts(stmts1, ctx)
        checkStmts(stmts2, ctx)

      // Print statement: check that the expression being printed is of an unknown type (any type)
      case s @ Stmt.Print(e: Expr) =>
        assertType(e, TUnknown(), ctx) match {
          case Some(t) => s.t = t
          case None    => // Can't infer type
        }

      // Println statement: check that the expression being printed is of an unknown type (any type)
      case s @ Stmt.Println(e: Expr) =>
        assertType(e, TUnknown(), ctx) match {
          case Some(t) => s.t = t
          case None    => // Can't infer type
        }

      // Read statement: check that the expression being read into is of type TInt or TChar
      case r @ Stmt.Read(e: Expr) =>
        val t = getExprType(e, ctx)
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
        } else {
          r.t = t
        }

      // Return statement: check that the expression being returned has the same type as the return type of the function
      case Stmt.Return(e: Expr) =>
        ctx.ret match {
          case Some(f) => assertType(e, f, ctx)
          case None    => ctx.errors ++= IllegalReturnError.basic(stmt.pos)
        }

      // While statement: check that the condition expression is of type TBool, and type check the body of the while loop
      case Stmt.While(e, stmts) =>
        // there could be a while loop inside a while loop
        val oldLoop = ctx.loopCheck
        ctx.loopCheck = true
        assertType(e, TBool(), ctx)
        checkStmts(stmts, ctx)
        ctx.loopCheck = oldLoop

      // Continue statement: check that the statement is within a loop
      case Stmt.Continue(_) =>
        if (!ctx.loopCheck) {
          ctx.errors ++= IllegalContinueError.basic(stmt.pos)
        }

      case Stmt.FuncContinue(_) =>
        throw new RuntimeException(
          "FuncContinue should not be in the AST at this point"
        )
    }
  }

  /** Retrieves the type of a function.
    * @param ident
    *   The identifier of the function.
    * @param ctx
    *   The type context.
    * @param err
    *   The error context.
    * @return
    *   The type of the function, if found.
    */
  def getFunctionType(
      ident: Ident,
      ctx: TypeCtx
  )(using
      err: ErrorContext
  ): Option[Symbol.Function] = {
    ctx.tbl._2.get(ident) match {
      case Some(x @ Symbol.Function(_, _)) => Some(x)
      case _ =>
        ctx.errors ++= ScopeError.func(ident)
        None
    }
  }

  /** Asserts that the given expression has the expected type.
    * @param e
    *   The expression to check.
    * @param t
    *   The expected type.
    * @param ctx
    *   The type context.
    * @param err
    *   The error context.
    */
  def assertType(e: Expr, t: Type, ctx: TypeCtx)(using
      err: ErrorContext
  ): Option[Type] =
    e match {
      // Pair literal: check that the type of the pair literal matches the expected type
      case Expr.PairLiteral(_) =>
        if (mustBe(e, t, TPair(TUnknown(), TUnknown()), ctx))
          Some(TPair(TUnknown(), TUnknown()))
        else None

      // Simple binary operation: check that the type of the binary operation matches the expected type, and type check the left and right operands
      case op: SimpleBinOp => {
        var ret: Option[Type] = None
        if (t !~> op.expectedType) {
          ctx.errors ++= TypeError.basic(e.pos, t, op.expectedType)
        } else {
          ret = Some(op.expectedType)
        }
        assertType(op.left, op.leftType, ctx)
        assertType(op.right, op.rightType, ctx)
        ret
      }

      // Comparison binary operation: check that the left and right operands are of type TInt or TChar, and that the result is of type TBool
      case op: ComparisonBinOp => {
        var ret: Option[Type] = Some(TBool())
        val t1 = getExprType(op.left, ctx)
        if (t1 !~> TInt() && t1 !~> TChar()) {
          ctx.errors ++= TypeError.basic(
            op.left.pos,
            "int or char",
            t1
          )
          ret = None
        }
        val t2 = getExprType(op.right, ctx)
        if (t2 !~> TInt() && t2 !~> TChar()) {
          ctx.errors ++= TypeError.basic(
            op.right.pos,
            "int or char",
            t2
          )
          ret = None
        }

        // Check that the types of the left and right operands match
        if (t1 !~> t2 || t2 !~> t1) {
          println(e.pos)
          ctx.errors ++= TypeError.basic(
            e.pos,
            t1,
            t2
          )
          ret = None
        }
        if (t !~> TBool()) {
          ctx.errors ++= TypeError.basic(
            e.pos,
            t,
            TBool()
          )
          ret = None
        }

        ret
      }

      // Equality binary operation: check that the right operand has the same type as the left operand, and that the result is of type TBool
      case op: EqualityBinOp => {
        val cmpType = getExprType(op.left, ctx)
        assertType(op.right, cmpType, ctx)
        cmpType match {
          case TUnknown(_) => throw RuntimeException(s"$op was unknown type")
          case _           => op.t = Some(cmpType)
        }
        if (mustBe(e, t, TBool(), ctx)) Some(Type.TBool()) else None
      }

      // Unary operation: check that the operand has the expected input type, and that the result has the expected output type
      case op: UnaryOp => {
        assertType(op.e, op.input, ctx)
        if (mustBe(e, t, op.output, ctx)) Some(op.output) else None
      }

      // Literal: check that the type of the literal matches the expected type
      case l: Literal => if (mustBe(e, t, l.t, ctx)) Some(l.t) else None

      // Identifier: check that the type of the identifier matches the expected type
      case Expr.Identifier(ident) => {
        val actualType = getExprType(e, ctx)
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
          None
        } else {
          Some(actualType)
        }
      }

      // Array element: check that the type of the array element matches the expected type, and that the indices are of type TInt
      case Expr.ArrayElem(ident, indices) => {
        val arrayType = ctx.tbl._1.get(ident) match {
          case Some(t) => t.ty
          case None => {
            ctx.errors ++= ScopeError.basic(ident)
            TUnknown(e.pos)
          }
        }
        indices.foreach(idx => { assertType(idx, TInt(), ctx) })

        val innerType = reduceArrayType(arrayType, indices.length, ctx)

        val array = (1 to indices.size).foldLeft(t) { case (a, _) =>
          TArray(a)
        }

        if (mustBe(e, array, arrayType, ctx)) Some(innerType) else None
      }

      // Array literal: check that the type of the array literal matches the expected type
      case l @ Expr.ArrayLiter(es) =>
        // Check that all of the values are the same type
        es match {
          case head :: _ =>
            val target = getExprType(head, ctx)
            val alltypes = es.foldLeft(Set[Type](target)) { (acc, e1) =>
              val real = getExprType(e1, ctx)
              if (
                (target !~> TArray(
                  TChar()
                ) || real !~> TString()) && target !~> real
              ) {
                acc + real
              } else {
                acc
              }
            }
            if (alltypes.size > 1) {
              ctx.errors ++= TypeError.special(
                e.pos,
                t,
                Seq(
                  "array literal mismatch",
                  s"literal contains mix of ${alltypes.map(_.prettyPrint(0)).mkString(" and ")}"
                )
              )
            }
          case _ =>
        }
        val arrType = getExprType(l, ctx)
        if (mustBe(e, t, arrType, ctx)) Some(arrType) else None

      // New pair: check that the type of the new pair matches the expected type
      case Expr.NewPair(e1, e2) => {
        val lt = getExprType(e1, ctx)
        val rt = getExprType(e2, ctx)
        if (mustBe(e, t, TPair(lt, rt), ctx)) Some(TPair(lt, rt)) else None
      }

      // Function call: check that the type of the function call matches the expected type, and that the arguments have the expected types
      case Expr.Call(ident, args) =>
        getFunctionType(ident, ctx) match {
          case Some(Symbol.Function(tFunc, tArgs)) =>
            mustBe(e, t, tFunc, ctx)
            if (args.size != tArgs.size) {
              ctx.errors ++= FunctionCallError.argCount(
                e.pos,
                ident,
                args.size,
                tArgs.size
              )
            }
            args.zip(tArgs).foreach { case (arg, tArg) =>
              assertType(arg, tArg, ctx)
            }
            Some(tFunc)
          case None => None
        }
      case _ => None
    }

  /** Retrieves the type of the given expression.
    * @param e
    *   The expression to check.
    * @param ctx
    *   The type context.
    * @param err
    *   The error context.
    * @return
    *   The type of the expression.
    */
  def getExprType(
      e: Expr,
      ctx: TypeCtx
  )(using err: ErrorContext): Type =
    e match {
      // Integer literal: return TInt
      case _: Expr.IntLiteral => TInt()

      // Boolean literal: return TBool
      case _: Expr.BoolLiteral => TBool()

      // Character literal: return TChar
      case _: Expr.CharLiteral => TChar()

      // String literal: return TString()
      case _: Expr.StrLiteral => TString()

      case _: Expr.PairLiteral => TPair(TUnknown(), TUnknown())

      case Expr.ArrayLiter(es) =>
        es match {
          case e :: _ => TArray(getExprType(e, ctx))
          case _      => TArray(TUnknown())
        }

      // Identifier: return the type of the identifier from the symbol table
      case Expr.Identifier(ident: Ident) =>
        ctx.tbl._1.get(ident) match {
          case Some(Symbol.Variable(t)) => t
          case None => {
            ctx.errors ++= ScopeError.advanced(ident, ctx.tbl)
            TUnknown(e.pos)
          }
        }

      // Array element: return the type of the array element from the symbol table, reduced by the number of indices
      case Expr.ArrayElem(ident: Ident, exprs: List[Expr]) =>
        ctx.tbl._1.get(ident) match {
          case Some(t) => reduceArrayType(t.ty, exprs.size, ctx)
          case None => {
            ctx.errors ++= ScopeError.basic(ident)
            TUnknown(e.pos)
          }
        }

      // First element of a pair: return the type of the first element of the pair
      case Expr.Fst(e: Expr) =>
        getExprType(e, ctx) match {
          case t @ TPair(x, _) => x
          case TErasedPair     => TErased
          case x => {
            ctx.errors ++= TypeError.basic(e.pos, "pair", x)
            TUnknown(e.pos)
          }
        }

      // Second element of a pair: return the type of the second element of the pair
      case Expr.Snd(e: Expr) =>
        getExprType(e, ctx) match {
          case t @ TPair(_, y) => y
          case TErasedPair     => TErased
          case x => {
            ctx.errors ++= TypeError.basic(e.pos, "pair", x)
            TUnknown(e.pos)
          }
        }
      case op: SimpleBinOp    => op.expectedType
      case _: ComparisonBinOp => Type.TBool()
      case _: EqualityBinOp   => Type.TBool()
      case _                  => TUnknown(e.pos)
    }

  /** Reduces the type of an array by the given number of dimensions.
    * @param t
    *   The type to reduce.
    * @param i
    *   The number of dimensions to reduce by.
    * @param ctx
    *   The type context.
    * @param err
    *   The error context.
    * @return
    *   The reduced type.
    */
  def reduceArrayType(t: Type, i: Int, ctx: TypeCtx)(using
      err: ErrorContext
  ): Type = {
    if (i == 0) return t
    t match {
      case TArray(newT) => reduceArrayType(newT, i - 1, ctx)
      case TString(pos) => reduceArrayType(TChar(pos), i - 1, ctx)
      case _ => {
        TypeError.special(t.pos, "Illegal array indexing")
        TUnknown(t.pos)
      }
    }
  }

  /** Asserts that the given expression has the expected type.
    * @param e
    *   The expression to check.
    * @param t
    *   The expected type.
    * @param acc
    *   The actual type.
    * @param ctx
    *   The type context.
    * @param err
    *   The error context.
    */
  def mustBe(e: Expr, t: Type, acc: Type, ctx: TypeCtx)(using
      err: ErrorContext
  ): Boolean = {
    val equiv = t ~~> acc
    if (!equiv) {
      ctx.errors ++= TypeError.basic(
        e.pos,
        t,
        acc
      )
    }
    equiv
  }

  // Utility extension method
  // "Reduces to"
  extension (t1: Type)
    def ~~>(t2: Type): Boolean = (t2 match {
      case TUnknown(_) => true
      case _           => false
    }) || (t1 match {
      case TString(_) if (t2 ~~> TArray(TChar())) => true

      case TArray(tarr) =>
        t2 match {
          case TArray(tarr_) => tarr ~~> tarr_
          case TUnknown(_)   => true
          case TFreeable     => true
          case _             => false
        }

      case TPair(tp1, tp2) =>
        t2 match {
          case TPair(tp1_, tp2_) => tp1 ~~> tp1_ && tp2 ~~> tp2_
          case TErasedPair       => true // Pair(Int, Int) ~~> Pair
          case TFreeable         => true
          case _                 => false
        }

      case TFreeable =>
        t2 match {
          case TArray(_)   => true
          case TPair(_, _) => true
          case TErasedPair => true
          case _           => false
        }

      case TErasedPair =>
        t2 match {
          case TPair(_, _) => true
          case TFreeable   => true
          case TErasedPair => true
          case _           => false
        }

      case TUnknown(_) => true

      case _ =>
        (t1, t2) match {
          case (TInt(_), TInt(_))         => true
          case (TBool(_), TBool(_))       => true
          case (TChar(_), TChar(_))       => true
          case (TString(_), TString(_))   => true
          case (TUnknown(_), TUnknown(_)) => true
          case (TFreeable, TFreeable)     => true
          case (TErased, TErased)         => true
          case _                          => false
        }
    })

  extension (t1: Type) def !~>(t2: Type): Boolean = !(t1 ~~> t2)
}
