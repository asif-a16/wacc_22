package wacc.backend.optimisation

import parsley.{Success, Result}
import wacc.error.{Errors}
import wacc.frontend.ast.{Raw, Type, Ident}
import wacc.frontend.ast.Expr._
import wacc.frontend.ast.Stmt._
import scala.collection.mutable.Stack
import wacc.frontend.ast.Type.{TInt, TBool, TString}
import wacc.frontend.ast.AST
import wacc.frontend.ast.SymbolTabled
import wacc.error.WaccError
import wacc.frontend.ast.Param
import wacc.error.WaccError.DivByZeroError
import wacc.frontend.ast.Type.TChar
import wacc.error.WaccError.ArithmeticError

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
    x && (!x) -> x
||:
    true || x -> true
    false || x -> x
    x || x -> x
    x || (!x) -> true

fst((1,x)) = 1
snd((x,2)) = 2
 */

object Constants {
  type ConstantTable = scala.collection.mutable.Map[Ident, Option[Literal]];
  class FoldCtx(
      val errors: Errors,
      table: ConstantTable = scala.collection.mutable.Map.empty
  ) {
    var inLoop = false
    var inIf = false 
    def inCond = inLoop || inIf
    private val stack: Stack[ConstantTable] = Stack(table)
    def tbl: ConstantTable = stack.top
    def pop() = stack.pop()
    def push(table: ConstantTable): Unit = stack.push(table)
    def replace(table: ConstantTable) = {
      stack.pop()
      stack.push(table)
    }
    // Reduce right to prioritise top of stack
    def get(e: Expr): Option[Literal] = e match {
      case Identifier(id) =>
        stack.filter(_.contains(id)).headOption.map(_(id)).flatten
      case _ => None
    }

    def update(e: Expr, l: Option[Literal]): Option[Literal] = e match {
      case Identifier(id) =>
        stack.filter(_.contains(id)).headOption match {
          // This ensures we update the most recent scope
          case Some(m) => {
            val old = m(id)
            if (old != None) m(id) = l
            old
          }
          // Cases for arrays and pairs
          case None => None
        }
      // Cases for arrays and pairs
      case _ => None
    }

    def update(e: Expr, l: Literal): Option[Literal] = update(e, Some(l))

    def remove(e: Expr): Option[Literal] = update(e, None)
  }

  def fold(ast: AST): Result[List[WaccError], AST] = {
    given ctx: FoldCtx = FoldCtx(List.newBuilder[WaccError])
    val newStmts =
      ast.stmts.stmts
        .map(fold_stmt(_)).removeDeclarations()

    ast.funcs.map(f => {
      ctx.replace(scala.collection.mutable.Map.empty)
      // Set parameters as unknown variables
      f.params.foreach((p: Param) => ctx.tbl(p.ident) = None)
      val newStmts =
        f.stmts.stmts
          .map(fold_stmt(_).asInstanceOf[Stmt[SymbolTabled]])
          .removeDeclarations()
      f.copy(stmts = f.stmts.copy(newStmts))
    })
    return Success(ast.copy(stmts = ast.stmts.copy(newStmts)))
  }

  def fold_stmt(
      stmt: Stmt[SymbolTabled]
  )(using ctx: FoldCtx): Stmt[SymbolTabled] = stmt match {
    case Declare(t, id, e) => {
      val newE = fold(e)

      // Don't need to bother declaring if it begins life as constant
      if (newE.isConstant() && !ctx.inCond) {
        // If e is constant and not in a loop
        // Add to our constant table
        ctx.tbl(id) = Some(newE.asInstanceOf[Literal])
      } else {
        // Make sure we know it's unknown in the future
        ctx.tbl(id) = None
      }
      Declare(t, id, newE)(stmt.pos).stbled
    }
    case Asgn(l, _r) =>
      val r = if (ctx.inCond) _r else fold(_r)
      val newStmt = Asgn(l, r)(stmt.pos).stbled
      l match {
        case Identifier(id) =>
          if (r.isConstant() && !ctx.inCond) {
            // Then update the value
            ctx.update(l, r.asInstanceOf[Literal])
            newStmt
          } else {
            // Now it has changed to an unknown value

            // If we are in a loop we would like to
            // declare this non-constant before the loop
            val old = ctx.remove(l)
            if (ctx.inCond && old != None) {
              newStmt
            } else {
              if (old != None) {
                Declare(old.get.getType(), id, r)(stmt.pos).stbled
              } else {
                // Don't redeclare
                newStmt
              }
            }
          }
        // TODO: Cases for pairs and arrays
        case _ => Asgn(l, r)(stmt.pos).stbled
      }

    case s @ Read(e) => {
      // Our variable is no longer constant
      e match {
        case id: Identifier => ctx.remove(id)
        // Cases for arrays/pairs
        case _ => ()
      }
      val res = Read(e)(s.pos).asInstanceOf[Read]
      res.t = s.t
      res
    }
    case Free(e) => Free(fold(e))(stmt.pos).stbled
    case Return(e) =>
      Return(fold(e))(stmt.pos).stbled // TODO: Constant functions
    case s @ Print(e) => {
      val res = Print(fold(e))(s.pos).asInstanceOf[Print]
      res.t = s.t
      res
    }
    case s @ Println(e) => {
      val res = Println(fold(e))(s.pos).asInstanceOf[Println]
      res.t = s.t
      res
    }

    case While[SymbolTabled](cond, body) => {
      val beforeInLoop = ctx.inLoop
      ctx.inLoop = true
      // New constant scope
      ctx.push(scala.collection.mutable.Map.empty)

      val newStmts = body.stmts.map(fold_stmt).removeDeclarations()
      ctx.inLoop = beforeInLoop
      ctx.pop()

      While(cond, body.copy(stmts = newStmts))(stmt.pos)
    }

    case If[SymbolTabled](cond, thenBranch, elseBranch) => {
      val newCond = fold(cond)
      val thenConsts: ConstantTable = scala.collection.mutable.Map()
      val elseConsts: ConstantTable = scala.collection.mutable.Map()

      val oldIf = ctx.inIf
      ctx.inIf =
        true // So that changed values are automatically not propagated
      ctx.push(thenConsts)
      val thenStmts = thenBranch.stmts.map(fold_stmt).removeDeclarations()

      ctx.replace(elseConsts)
      val elseStmts = elseBranch.stmts.map(fold_stmt).removeDeclarations()

      ctx.pop()
      ctx.inIf = oldIf

      If(
        newCond,
        thenBranch.copy(stmts = thenStmts),
        elseBranch.copy(stmts = elseStmts)
      )(stmt.pos)
    }

    case s @ Begin[SymbolTabled](stmts) => {
      val oldLoop = ctx.inLoop
      val oldIf = ctx.inIf
      if (s.redefiner == None) {
        ctx.inLoop = oldLoop
        ctx.inIf = oldIf
      } else {
        ctx.inLoop = false 
        ctx.inIf = false 
        ctx.push(scala.collection.mutable.Map())
      }
      val newStmts = stmts.stmts.map(fold_stmt)
      if (s.redefiner != None) ctx.pop()
      ctx.inLoop = oldLoop
      ctx.inIf = oldIf
      Begin[SymbolTabled](
        stmts.copy(stmts =
          newStmts.removeDeclarations()
        )
      )(stmt.pos)
    }

    case Exit(e) => Exit(fold(e))(stmt.pos).stbled

    case x => x

  }

  def fold(expr: Expr)(using ctx: FoldCtx): Expr =
    expr match {
      case e @ Mul(l, r) =>
        handleBinaryOp[Int](l, r, math.multiplyExact(_, _), e, IntLiteral(_)) {
          case (Some(0), _, _)       => IntLiteral(0) // 0*x = 0
          case (Some(1), _, unknown) => unknown // 1*x = x
          case _                     => e
        }

      case e @ Div(l, r) =>
        handleBinaryOp[Int](l, r, _ / _, e, IntLiteral(_)) {
          case (Some(0), true, _) => {
            ctx.errors += DivByZeroError(e.pos, None)
            e
          }
          case (Some(0), false, _)      => IntLiteral(0) // 0/x = 0
          case (Some(1), true, unknown) => unknown // x/1 = x
          case _                        => e
        }

      case e @ Mod(n, b) =>
        handleBinaryOp[Int](n, b, _ % _, e, IntLiteral(_)) {
          case (Some(0), _, _) => IntLiteral(0) // 0%x = 0
          case (_, true, _) if b match {
                case IntLiteral(0) => true
                case _             => false
              } => {
            ctx.errors += DivByZeroError(e.pos, None)
            e
          }
          case (_, true, _) if b match {
                case IntLiteral(1) => true
                case _             => false
              } =>
            IntLiteral(0) // x%1 = 0
          case _ => e
        }

      case e @ Add(l, r) =>
        handleBinaryOp[Int](l, r, Math.addExact(_, _), e, IntLiteral(_)) {
          case (Some(0), _, unknown) => unknown // 0+x = x
          case (_, false, unknown) if r match {
                case Neg(y) => true
                case _      => false
              } =>
            fold(
              Sub(
                l,
                r match {
                  case Neg(y) => y
                  case _      => e
                }
              ): Expr
            ) // x+(-y) = x-y
          case _ =>
            // Check for pattern ax+bx=(a+b)x
            (l, r) match {
              case (Mul(a, x1), Mul(b, x2)) if x1 == x2 =>
                fold(Mul(Add(a, b): Expr, x1): Expr) // ax+bx = (a+b)x
              case _ => e
            }
        }

      case e @ Sub(l, r) =>
        handleBinaryOp[Int](l, r, math.subtractExact(_, _), e, IntLiteral(_)) {
          case (_, true, _) if r match {
                case IntLiteral(0) => true
                case _             => false
              } =>
            l // x-0 = x
          case (Some(0), false, unknown) => Neg(unknown) // 0-x = -x
          case (_, false, unknown) if r match {
                case Neg(y) => true
                case _      => false
              } =>
            fold(
              Add(
                l,
                r match {
                  case Neg(y) => y
                  case _      => e
                }
              ): Expr
            ) // x-(-y) = x+y
          case _ =>
            // Check for pattern ax-bx=(a-b)x
            (l, r) match {
              case (Mul(a, x1), Mul(b, x2)) if x1 == x2 =>
                fold(Mul(Sub(a, b): Expr, x1): Expr) // ax-bx = (a-b)x
              case _ => e // which also handles x-x=0
            }
        }

      case e @ And(l, r) =>
        handleBinaryOp[Boolean](l, r, _ && _, e, BoolLiteral(_)) {
          case (Some(true), _, unknown) => unknown // true && x = x
          case (Some(false), _, _) => BoolLiteral(false) // false && x = false
          case _                   => e
        }
      case e @ Or(l, r) =>
        handleBinaryOp[Boolean](l, r, _ || _, e, BoolLiteral(_)) {
          case (Some(true), _, _) => BoolLiteral(true) // true || x = true
          case (Some(false), _, unknown) => unknown // false || x = x
          case _                         => e
        }
      case x @ Greater(l, r)   => fold_cmp(r, l, false, x) // l > r => r - l < 0
      case x @ GreaterEq(l, r) => fold_cmp(r, l, true, x)
      case x @ Less(l, r)      => fold_cmp(l, r, false, x)
      case x @ LessEq(l, r)    => fold_cmp(l, r, true, x)
      case x @ Eq(l, r)        => fold_eq(l, r, false, x)
      case x @ Neq(l, r)       => fold_eq(l, r, true, x)
      case Not(e) =>
        fold(e) match {
          case x @ Eq(l, r) => {
            val neq = Neq(l, r)(x.pos).asInstanceOf[EqualityBinOp]
            neq.t = x.t // pass on the equality type
            fold(neq) // !(x == y) -> (x != y)
          }
          case x @ Neq(l, r) => {
            val eq = Eq(l, r)(x.pos).asInstanceOf[EqualityBinOp]
            eq.t = x.t // pass on the equality type
            fold(eq) // !(x != y) -> (x == y)
          }
          case BoolLiteral(x) => BoolLiteral(!x)
          case And(l, r) =>
            fold(Or(Not(l): Expr, Not(r): Expr): Expr) // !(x && y) -> !x || !y
          case Or(l, r) => fold(And(Not(l): Expr, Not(r): Expr): Expr)
          case x        => Not(x)
        }
      case Neg(e) =>
        fold(e) match {
          case IntLiteral(n) => IntLiteral(n * -1) // Theoretically impossible?
          case Add(l, r) => fold(Sub(Neg(l): Expr, r): Expr) // -(x+y) = (-x)-y
          case Sub(l, r) => fold(Sub(r, l): Expr) // -(x-y) = y-x
          case Neg(x)    => x // --x = x
          case x         => Neg(x)
        }
      case Len(e)            => Len(fold(e)) // E.g. len(a[1+2])
      case Ord(e)            => Ord(fold(e)) // E.g. ord(a[1+2])
      case Chr(e)            => Chr(fold(e)) // E.g. chr(a[1+2])
      case ArrayElem(id, is) => ArrayElem(id, is.map(fold))
      case Fst(e)            => Fst(fold(e)) // fst(e[1+2])
      case Snd(e)            => Snd(fold(e))
      case ArrayLiter(es)    => ArrayLiter(es.map(fold))
      case NewPair(l, r)     => NewPair(fold(l), fold(r))
      case c@Call(id, args)  => {
        val res = c.copy(args = args.map(fold))(c.pos)
        res
      }
      case x: Identifier     => if (ctx.inLoop) expr else ctx.get(x).getOrElse(expr) // Propagation!
      case _                 => expr
    }

  /** Helper for handling binary operations with constant folding
    * @param left
    *   The left expression
    * @param right
    *   The right expression
    * @param op
    *   The binary operation to apply if both values are known
    * @param original
    *   The original expression (for fallback)
    * @param specialCases
    *   Function to handle special cases based on (knownValue, isRightKnown,
    *   unknownExpr)
    */
  private def handleBinaryOp[T](
      left: Expr,
      right: Expr,
      op: (T, T) => T,
      original: Expr,
      constructor: (T => Expr)
  )(
      specialCases: (Option[T], Boolean, Expr) => Expr
  )(using ctx: FoldCtx): Expr = {
    val (lVal, rVal) = getVals[T](fold(left): Expr, fold(right): Expr)
    val (lKnown, rKnown) = (lVal.isDefined, rVal.isDefined)

    if (lKnown && rKnown) {
      try {
        constructor(op(lVal.get, rVal.get))
      } catch {
        case _: ArithmeticException => {
          if (rVal == IntLiteral(0)) {
            ctx.errors += DivByZeroError(right.pos, None)
          } else {
            ctx.errors += ArithmeticError(left.pos, None)
          }
          original
        }
      }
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
        Returns l and r, but if their value is known, then Some(x: Int)
        Otherwise, None
   */
  private def getVals[T](l: Expr, r: Expr): (Option[T], Option[T]) = (
    l match {
      case IntLiteral(x)  => Some(x.asInstanceOf[T])
      case BoolLiteral(x) => Some(x.asInstanceOf[T])
      case CharLiteral(x) => Some(x.asInstanceOf[T])
      case _              => None
    },
    r match {
      case IntLiteral(y)  => Some(y.asInstanceOf[T])
      case BoolLiteral(y) => Some(y.asInstanceOf[T])
      case CharLiteral(x) => Some(x.asInstanceOf[T])
      case _              => None
    }
  )

  // Considers form e < 0 or e <= 0
  // Where e = l - r
  private def fold_cmp(
      l: Expr,
      r: Expr,
      inclusive: Boolean,
      expr: ComparisonBinOp
  )(using
      FoldCtx
  ): Expr = expr.t.get match {
    case TInt(_) => {
      val e: Expr = fold(Sub(l, r): Expr)
      // Now we have a simplified e, we can compare to 0
      e match {
        case IntLiteral(x) => BoolLiteral(if (inclusive) x <= 0 else x < 0)
        case _             => denormaliseCmp(e, inclusive)
      }
    }
    case TBool(_) => {
      handleBinaryOp[Boolean](
        l,
        r,
        (l: Boolean, r: Boolean) => l < r || (inclusive && l == r),
        expr,
        BoolLiteral(_)
      ) { case _ =>
        expr
      }
    }
    case TChar(_) => {
      val (lc, rc) = getVals[Char](fold(l), fold(r))
      if (lc != None && rc != None) {
        BoolLiteral((lc.get < rc.get) || (inclusive && lc.get == rc.get))
      } else {
        expr
      }
    }
    case _ => expr
  }

  // Take comparison of form e < 0 or e <= 0
  // And "denormalise" it
  // E.g. -x <= 0 -> x >= 0
  // (x-y) < 0 -> x < y -> y > x
  private def denormaliseCmp(e: Expr, inclusive: Boolean): Expr =
    val constructor: (Expr, Expr) => Expr =
      if (inclusive) GreaterEq(_, _) else Greater(_, _)
    e match {
      case Neg(x)    => constructor(x, IntLiteral(0))
      case Sub(x, y) => constructor(y, x)
      case _         => e
    }

  // Fold x == y or x != y
  private def fold_eq(l: Expr, r: Expr, negate: Boolean, e: EqualityBinOp)(using
      FoldCtx
  ): Expr = {
    e.t.get match {
      case TInt(_) => {
        // We follow the same strategy as with <, >, <=, >=
        val e = fold(Sub(l, r): Expr) // Now it's l-r == 0
        e match {
          case IntLiteral(x) => BoolLiteral(x == 0 ^ negate)
          case _             => denormaliseEq(e, negate)
        }
      }
      case TBool(_) =>
        handleBinaryOp[Boolean](l, r, _ == _ ^ negate, e, BoolLiteral(_)) {
          case (Some(true), _, unknown)  => unknown
          case (Some(false), _, unknown) => Neg(unknown)
          case _                         => e
        }
      case TChar(_) => {
        val (lc, rc) = getVals[Char](fold(l), fold(r))
        if (lc != None && rc != None) {
          BoolLiteral(lc.get == rc.get ^ negate)
        } else {
          e
        }
      }
      case _ =>
        e // If anything else (like pair or arr) we will just compare at runtime
    }
  }

  // (x-y) == 0 -> x == y
  // -y != 0 -> y != 0
  private def denormaliseEq(e: Expr, negate: Boolean): Expr =
    val constructor: (Expr, Expr) => Expr = if (negate) Neq(_, _) else Eq(_, _)
    e match {
      case Sub(x, y) => {
        val res = constructor(x, y).asInstanceOf[EqualityBinOp]
        res.t = Some(TInt())
        res
      }
      case Neg(x) => {
        val res = constructor(x, IntLiteral(0)).asInstanceOf[EqualityBinOp]
        res.t = Some(TInt())
        res
      }
      case _ => e
    }

  // private def getValue(e: Expr)(using ctx: FoldCtx): Option[Literal] = e match {
  //   case x: Literal => x
  //   case Identifier(x) => ctx.tbl._1(x).value
  //   case _ => None
  // }

  // E.g., x = 3
  // l = x, y = 3
  // NOTE: r should be folded before passed in
  // (avoids duplicate folds)
  // private def giveValue(l: Expr, r: Expr)(using ctx: FoldCtx): Unit = {
  //   val value = getValue(r)
  //   val newTbl = fold(l) match {
  //     case Identifier(x) => {
  //       val variable = ctx.tbl._1(x)
  //       ctx.tbl.copy(_1 = ctx.tbl._1.updated(x, variable.copy(value = value)))
  //     }
  //     // Array and pair cases ...
  //     case _ => ctx.tbl
  //   }
  //   ctx.replace(newTbl)
  // }

  // Give id a value of e
  def giveValue(id: Ident, e: Expr)(using
      ctx: FoldCtx
  ): Unit = {
    e match {
      case l: Literal => {
        if (!ctx.inCond) {
          // Don't propagate constants in loops
          ctx.tbl(id) = Some(l)
        }
      }
      case _ => // Do nothing, not constant
    }
  }

  extension (e: Expr) {
    def isConstant(): Boolean = e match {
      case l: Literal => l.getType().isPrimitive
      case _          => false
    }
  }

  extension (l: Literal) {
    def getType(): Type.Type = l match {
      case IntLiteral(_)  => TInt()
      case BoolLiteral(_) => TBool()
      case CharLiteral(_) => TChar()
      case StrLiteral(_) => TString()
    }
  }

  extension (s: Stmt[Raw]) {
    def stbled: Stmt[SymbolTabled] = s.asInstanceOf[Stmt[SymbolTabled]]
  }

  extension (stmts: List[Stmt[SymbolTabled]]) {
    // Any declarations that end up being constant can be removed
    def removeDeclarations()(using ctx: FoldCtx): List[Stmt[SymbolTabled]] =
      stmts.map(s =>
        s match {
          case Declare(t, id, e) =>
            if (ctx.get(Identifier(id)) == None || !t.isPrimitive) s else Skip
          case Asgn(l, r) => {
            println(s"$l = $r")
            if (ctx.get(l) == None || !r.isConstant()) s else Skip
          }
          case b: Begin[SymbolTabled] =>
            b.redefiner match {
              case Some(id) => {
                // If this begin exists to redefine id then we should
                // check if id still has a declaration in this scope:
                if (ctx.tbl.get(id) != None) {
                  // Has no redeclaration
                  b.redefiner = None
                }
                b
              }
              case None => s
            }
          case _ => s
        }
      )
  }

  extension (t: Type.Type) {
    def isPrimitive: Boolean = t match {
      case TInt(_)  => true
      case TBool(_) => true
      case TChar(_) => true
      case _        => false
    }
  }
}
