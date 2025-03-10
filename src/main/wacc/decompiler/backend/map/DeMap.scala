package wacc.decompiler.backend.map

import wacc.decompiler.backend.aet._

import wacc.frontend.ast.Stmt.Stmt
import wacc.frontend.ast.Expr.Expr
import wacc.frontend.ast._

import scala.language.implicitConversions

def mapFunc(func: List[AETInstr])(using Map[String, Expr]): List[Stmt[Raw]] = {
  val necessaryVars = getAllVars(func)

  val declarations = necessaryVars
    .map(v =>
      Stmt.Declare(
        Type.TUnknown(),
        mapVarIdent(v),
        Expr.IntLiteral(0): Expr
      ): Stmt[Raw]
    )
    .toList

  // Map the instructions as before
  declarations ++ mapInstrs(func)
}

// Get all variables appearing in the program
def getAllVars(instrs: Seq[AETInstr]): Set[AET.Var] = instrs.flatMap {
  case AET.Asgn(v, e) => getAllVars(e) :+ v
  case AET.IfElse(e, s1, s2) =>
    getAllVars(e) ++ getAllVars(s1) ++ getAllVars(s2)
  case AET.While(e, s) => getAllVars(e) ++ getAllVars(s)
  case AET.Call(_, a)  => a.flatMap(getAllVars)
  case AET.Read(v)     => Seq(v)
  case AET.Print(e)    => getAllVars(e)
  case AET.Println()   => Nil
  case AET.Exit(e)     => getAllVars(e)
}.toSet

def getAllVars(expr: AETExpr): Seq[AET.Var] = expr match {
  case u: BinaryAETExpr => getAllVars(u.lhs) ++ getAllVars(u.rhs)
  case u: UnaryAETExpr  => getAllVars(u.expr)
  case u: AET.Var       => Seq(u)
  case _                => Nil
}

// Original helper functions remain unchanged
def mapInstrs(func: List[AETInstr])(using Map[String, Expr]): List[Stmt[Raw]] =
  func.map {
    case AET.Asgn(v, e) => Stmt.Asgn(mapVar(v), mapExpr(e))
    case AET.IfElse(e, s1, s2) =>
      Stmt.If(mapExpr(e), mapRaw(s1), mapRaw(s2))
    case AET.While(e, s) =>
      Stmt.While(mapExpr(e), mapRaw(s))
    case AET.Exit(e)    => Stmt.Exit(mapExpr(e))
    case AET.Read(v)    => Stmt.Read(mapVar(v))
    case AET.Print(e)   => Stmt.Print(mapExpr(e))
    case AET.Println()  => Stmt.Println(Expr.StrLiteral(""): Expr)
    case AET.Call(_, _) => println("Call not supported yet"); Stmt.Skip
  }

def mapRaw(s: Seq[AETInstr])(using Map[String, Expr]): Raw = Raw(
  mapInstrs(s.toList)
)

def mapExpr(expr: AETExpr)(using consts: Map[String, Expr]): Expr = expr match {
  case AET.Imm(value)  => Expr.IntLiteral(value)
  case AET.Const(name) => consts(name)
  case AET.Neg(e)      => Expr.Neg(mapExpr(e))
  case AET.Not(e)      => Expr.Not(mapExpr(e))
  case AET.Add(e1, e2) => Expr.Add(mapExpr(e1), mapExpr(e2))
  case AET.Sub(e1, e2) => Expr.Sub(mapExpr(e1), mapExpr(e2))
  case AET.Mul(e1, e2) => Expr.Mul(mapExpr(e1), mapExpr(e2))
  case AET.Div(e1, e2) => Expr.Div(mapExpr(e1), mapExpr(e2))
  case AET.Mod(e1, e2) => Expr.Mod(mapExpr(e1), mapExpr(e2))
  case AET.Eq(e1, e2)  => Expr.Eq(mapExpr(e1), mapExpr(e2))
  case AET.Gt(e1, e2)  => Expr.Greater(mapExpr(e1), mapExpr(e2))
  case AET.Lt(e1, e2)  => Expr.Less(mapExpr(e1), mapExpr(e2))
  case AET.Neq(e1, e2) => Expr.Neq(mapExpr(e1), mapExpr(e2))
  case AET.Lte(e1, e2) => Expr.LessEq(mapExpr(e1), mapExpr(e2))
  case AET.Gte(e1, e2) => Expr.GreaterEq(mapExpr(e1), mapExpr(e2))
  case AET.And(e1, e2) => Expr.And(mapExpr(e1), mapExpr(e2))
  case AET.Or(e1, e2)  => Expr.Or(mapExpr(e1), mapExpr(e2))
  case AET.Xor(e1, e2) =>
    mapExpr(
      AET.And(
        AET.Or(e1, e2),
        AET.Not(AET.And(e1, e2))
      )
    )
  case v: AET.Var => mapVar(v)
}

def mapVar(v: AET.Var): Expr =
  Expr.Identifier(mapVarIdent(v))

def mapVarIdent(v: AET.Var): Ident =
  Ident(v.id)
