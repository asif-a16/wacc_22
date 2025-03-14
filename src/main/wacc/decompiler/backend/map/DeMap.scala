package wacc.decompiler.backend.map

import wacc.decompiler.backend.aet._
import wacc.decompiler.backend.map.Wacc._
import wacc.decompiler.backend.map.Type._

import scala.language.implicitConversions

/** Maps a list of AET instructions to a list of Wacc statements.
  *
  * @param func
  *   the list of AET instructions
  * @param Map
  *   the implicit map of constants
  * @return
  *   the list of Wacc statements
  */
def mapFunc(
    func: List[AETInstr]
)(using Map[String, WaccExpr]): List[WaccStmt] = {
  val necessaryVars = getAllVars(func)

  val declarations = necessaryVars
    .map(v => WDeclare(TNone, mapVar(v), WEmpty()))
    .toList

  declarations ++ mapInstrs(func)
}

/** Retrieves all variables used in a sequence of AET instructions.
  *
  * @param instrs
  *   the sequence of AET instructions
  * @return
  *   the set of variables used
  */
def getAllVars(instrs: Seq[AETInstr]): Set[AET.Var] = instrs.flatMap {
  case AET.Asgn(v, e)       => getAllVars(e) ++ getAllVars(v)
  case AET.Declare(_, v)    => getAllVars(v)
  case AET.IfElse(e, s1, s2) =>
    getAllVars(e) ++ getAllVars(s1) ++ getAllVars(s2)
  case AET.While(e, s)   => getAllVars(e) ++ getAllVars(s)
  case AET.Call(e, _, a)    => getAllVars(e) ++ a.flatMap(x => getAllVars(x._2))
  case AET.Read(_, v, _) => Seq(v)
  case AET.Print(_, e)   => getAllVars(e)
  case AET.Println()     => Nil
  case AET.Exit(e)       => getAllVars(e)
  case AET.Return(e)     => getAllVars(e)
}.toSet

/** Retrieves all variables used in an AET expression.
  *
  * @param expr
  *   the AET expression
  * @return
  *   the sequence of variables used
  */
def getAllVars(expr: AETExpr): Seq[AET.Var] = expr match {
  case u: BinaryAETExpr => getAllVars(u.lhs) ++ getAllVars(u.rhs)
  case u: UnaryAETExpr  => getAllVars(u.expr)
  case u: AET.Var       => Seq(u)
  case _                => Nil
}

/** Maps a sequence of AET instructions to a sequence of Wacc statements.
  *
  * @param func
  *   the sequence of AET instructions
  * @param Map
  *   the implicit map of constants
  * @return
  *   the sequence of Wacc statements
  */
def mapInstrs(func: Seq[AETInstr])(using Map[String, WaccExpr]): Seq[WaccStmt] =
  func.map {
    case AET.Asgn(v, e) => WAsgn(mapExpr(v), mapExpr(e))
    case AET.Declare(t, v) => WDeclare(t, mapExpr(v), WEmpty())
    case AET.IfElse(e, s1, s2) =>
      WIfElse(mapExpr(e), mapInstrs(s1), mapInstrs(s2))
    case AET.While(e, s) =>
      WWhile(mapExpr(e), mapInstrs(s))
    case AET.Exit(e)         => WExit(mapExpr(e))
    case AET.Read(t, v, e)   => WRead(t, mapVar(v), mapExpr(e))
    case AET.Print(t, e)     => WPrint(t, mapExpr(e))
    case AET.Println()       => WPrintln(TString, WString(""))
    case AET.Return(e)       => WReturn(mapExpr(e))
    case AET.Call(x, id, e)  => WAsgn(mapExpr(x), WCall(id, e.map((x, y) => (x, TNone, mapExpr(y)))))
  }

/** Maps an AET expression to a Wacc expression.
  *
  * @param expr
  *   the AET expression
  * @param consts
  *   the implicit map of constants
  * @return
  *   the Wacc expression
  */
def mapExpr(expr: AETExpr)(using consts: Map[String, WaccExpr]): WaccExpr =
  expr match {
    case AET.Empty()                       => WEmpty()
    case AET.Imm(value)                    => WInt(value)
    case AET.Const(name)                   => consts(name)
    case AET.ArrAccess(v, e)               => WArrAccess(mapExpr(v), mapExpr(e))
    case AET.Array(s)                      => WArray(s.map(mapExpr(_)))
    case AET.Neg(e)                        => WNeg(mapExpr(e))
    case AET.Not(e)                        => WNot(mapExpr(e))
    case AET.Add(e1, e2)                   => WAdd(mapExpr(e1), mapExpr(e2))
    case AET.Sub(_: AET.Array, AET.Imm(4)) => WEmpty()
    case AET.Sub(AET.Array(x), AET.Imm(0)) =>
      if (x.length > 0) mapExpr(AET.Array(x.tail))
      else WArray(Seq())
    case AET.Sub(e1, e2)                   => WSub(mapExpr(e1), mapExpr(e2))
    case AET.Mul(e1, e2)                   => WMul(mapExpr(e1), mapExpr(e2))
    case AET.Div(e1, e2)                   => WDiv(mapExpr(e1), mapExpr(e2))
    case AET.Mod(e1, e2)                   => WMod(mapExpr(e1), mapExpr(e2))
    case AET.Eq(e1, e2)                    => WEq(mapExpr(e1), mapExpr(e2))
    case AET.Gt(e1, e2)                    => WGt(mapExpr(e1), mapExpr(e2))
    case AET.Lt(e1, e2)                    => WLt(mapExpr(e1), mapExpr(e2))
    case AET.Neq(e1, e2)                   => WNeq(mapExpr(e1), mapExpr(e2))
    case AET.Lte(e1, e2)                   => WLte(mapExpr(e1), mapExpr(e2))
    case AET.Gte(e1, e2)                   => WGte(mapExpr(e1), mapExpr(e2))
    case AET.And(e1, e2)                   => WAnd(mapExpr(e1), mapExpr(e2))
    case AET.Or(e1, e2)                    => WOr(mapExpr(e1), mapExpr(e2))
    case AET.Xor(e1, e2) =>
      mapExpr(
        AET.Or(
          AET.And(e1, AET.Not(e2)),
          AET.And(AET.Not(e1), e2)
        )
      )
    case v: AET.Var => mapVar(v)
  }

/** Maps an AET variable to a Wacc expression.
  *
  * @param v
  *   the AET variable
  * @return
  *   the Wacc expression
  */
def mapVar(v: AET.Var): WaccExpr =
  WVar(v.id)
