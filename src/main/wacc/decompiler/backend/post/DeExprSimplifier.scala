package wacc.decompiler.backend.post

import wacc.decompiler.backend.map._
import wacc.decompiler.backend.map.Wacc._

def repeatSimplify(stmts: List[WaccStmt]): List[WaccStmt] = {
  val simplified = simplifyExprs(stmts)
  if (simplified == stmts) stmts
  else repeatSimplify(simplified)
}

def simplifyExprs(stmts: List[WaccStmt]): List[WaccStmt] = {
  var remaining = stmts
  var result = List.empty[WaccStmt]

  while (remaining.nonEmpty) {
    remaining match {
      case WDeclare(t, i, e) :: rest =>
        result = result :+ WDeclare(t, i, simplifyExpr(e))
        remaining = rest
      case WAsgn(i, e) :: rest =>
        result = result :+ WAsgn(i, simplifyExpr(e))
        remaining = rest
      case WIfElse(cond, ifBlock, elseBlock) :: rest =>
        result = result :+ WIfElse(
          simplifyExpr(cond),
          simplifyExprs(ifBlock.toList),
          simplifyExprs(elseBlock.toList)
        )
        remaining = rest
      case WWhile(cond, body) :: rest =>
        result =
          result :+ WWhile(simplifyExpr(cond), simplifyExprs(body.toList))
        remaining = rest
      case WBegin(stmts) :: rest =>
        result = result :+ WBegin(simplifyExprs(stmts.toList))
        remaining = rest
      case WPrint(t, e) :: rest =>
        result = result :+ WPrint(t, simplifyExpr(e))
        remaining = rest
      case x :: rest =>
        result = result :+ x
        remaining = rest
      case Nil =>
        remaining = Nil
    }
  }

  result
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

  case WEq(a, WBool(true))   => simplifyExpr(a)
  case WEq(WBool(true), b)   => simplifyExpr(b)
  case WEq(a, WBool(false))  => WNot(simplifyExpr(a))
  case WEq(WBool(false), b)  => WNot(simplifyExpr(b))
  case WNeq(a, WBool(true))  => WNot(simplifyExpr(a))
  case WNeq(WBool(true), b)  => WNot(simplifyExpr(b))
  case WNeq(a, WBool(false)) => simplifyExpr(a)
  case WNeq(WBool(false), b) => simplifyExpr(b)

  case WNeq(a, b) if a == b           => WBool(false)
  case WNeq(WInt(x), WInt(y))         => WBool(x != y)
  case WNeq(WBool(x), WBool(y))       => WBool(x != y)
  case WNeq(WChar(x), WChar(y))       => WBool(x != y)
  case WNeq(WString(x), WString(y))   => WBool(x != y)
  case WNeq(WArray(x), WArray(y))     => WBool(x != y)
  case WNeq(WPair(x, y), WPair(z, w)) => WBool(x != z || y != w)

  case WNot(WBool(b))   => WBool(!b)
  case WNot(WNot(e))    => simplifyExpr(e)
  case WNot(WNeq(a, b)) => WEq(simplifyExpr(a), simplifyExpr(b))
  case WNot(WEq(a, b))  => WNeq(simplifyExpr(a), simplifyExpr(b))

  case WOr(l, WBool(true))  => WBool(true)
  case WOr(WBool(true), r)  => WBool(true)
  case WOr(l, WBool(false)) => l
  case WOr(WBool(false), r) => r

  case WAnd(l, WBool(false)) => WBool(false)
  case WAnd(WBool(false), r) => WBool(false)
  case WAnd(l, WBool(true))  => l
  case WAnd(WBool(true), r)  => r

  case WEq(a, b)  => WEq(simplifyExpr(a), simplifyExpr(b))
  case WNeq(a, b) => WNeq(simplifyExpr(a), simplifyExpr(b))
  case WOr(l, r)  => WOr(simplifyExpr(l), simplifyExpr(r))
  case WAnd(l, r) => WAnd(simplifyExpr(l), simplifyExpr(r))
  case WNot(e)    => WNot(simplifyExpr(e))

  case WAdd(WInt(x), WInt(y)) => WInt(x + y)
  case WSub(WInt(x), WInt(y)) => WInt(x - y)
  case WMul(WInt(x), WInt(y)) => WInt(x * y)
  case WDiv(WInt(x), WInt(y)) => WInt(x / y)
  case WMod(WInt(x), WInt(y)) => WInt(x % y)
  case WNeg(WInt(x))          => WInt(-x)

  case other => other
}
