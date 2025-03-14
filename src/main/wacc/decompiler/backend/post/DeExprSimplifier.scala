package wacc.decompiler.backend.post

import wacc.decompiler.backend.map._
import wacc.decompiler.backend.map.Wacc._

def repeatSimplify(stmts: List[WaccStmt]): List[WaccStmt] = {
  val simplified = simplifyExprs(stmts)
  if (simplified == stmts) stmts
  else repeatSimplify(simplified)
}

def simplifyExprs(stmts: List[WaccStmt]): List[WaccStmt] = stmts match {
  case WDeclare(t, i, e) :: rest =>
    WDeclare(t, i, simplifyExpr(e)) :: simplifyExprs(rest)
  case WAsgn(i, e) :: rest =>
    WAsgn(i, simplifyExpr(e)) :: simplifyExprs(rest)
  case WIfElse(cond, ifBlock, elseBlock) :: rest =>
    WIfElse(
      simplifyExpr(cond),
      simplifyExprs(ifBlock.toList),
      simplifyExprs(elseBlock.toList)
    ) :: simplifyExprs(rest)
  case WWhile(cond, body) :: rest =>
    WWhile(simplifyExpr(cond), simplifyExprs(body.toList)) :: simplifyExprs(
      rest
    )
  case WBegin(stmts) :: rest =>
    WBegin(simplifyExprs(stmts.toList)) :: simplifyExprs(rest)
  case x :: rest => x :: simplifyExprs(rest)
  case Nil       => Nil
}

// Find common patterns and remove them
def simplifyExpr(expr: WaccExpr): WaccExpr = expr match {
  case WEq(a, b) if a == b           => WBool(true)
  case WEq(WInt(x), WInt(y))         => WBool(x == y)
  case WEq(WBool(x), WBool(y))       => WBool(x == y)
  case WEq(WChar(x), WChar(y))       => WBool(x == y)
  case WEq(WString(x), WString(y))   => WBool(x == y)
  case WEq(WArray(x), WArray(y))     => WBool(x == y)
  case WEq(WPair(x, y), WPair(z, w)) => WBool(x == z && y == w)

  case WNeq(a, b) if a == b           => WBool(false)
  case WNeq(WInt(x), WInt(y))         => WBool(x != y)
  case WNeq(WBool(x), WBool(y))       => WBool(x != y)
  case WNeq(WChar(x), WChar(y))       => WBool(x != y)
  case WNeq(WString(x), WString(y))   => WBool(x != y)
  case WNeq(WArray(x), WArray(y))     => WBool(x != y)
  case WNeq(WPair(x, y), WPair(z, w)) => WBool(x != z || y != w)

  case WOr(l, WBool(true))  => WBool(true)
  case WOr(WBool(true), r)  => WBool(true)
  case WOr(l, WBool(false)) => l
  case WOr(WBool(false), r) => r

  case WEq(a, b)  => WEq(simplifyExpr(a), simplifyExpr(b))
  case WNeq(a, b) => WNeq(simplifyExpr(a), simplifyExpr(b))
  case WOr(l, r)  => WOr(simplifyExpr(l), simplifyExpr(r))
  case WAnd(l, r) => WAnd(simplifyExpr(l), simplifyExpr(r))
  case other      => other
}
