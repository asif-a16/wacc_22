package wacc.decompiler.backend.pre

import wacc.decompiler.backend.map._
import wacc.decompiler.backend.map.Wacc._

type ArgMap = Map[String, Seq[(String, Type, WaccExpr)]]

def findArgs(expr: WaccExpr): ArgMap = expr match {
  case WCall(name, args) => Map(name -> args)
  case _                 => Map()
}

def findArgs(stmts: Seq[WaccStmt]): ArgMap = {
  stmts.flatMap {
    case WDeclare(_, _, expr) => findArgs(expr)
    case WAsgn(_, expr)       => findArgs(expr)
    case WPrint(_, expr)      => findArgs(expr)
    case WPrintln(_, expr)    => findArgs(expr)
    case WExit(expr)          => findArgs(expr)
    case WReturn(expr)        => findArgs(expr)
    case WIfElse(cond, ifBlock, elseBlock) =>
      findArgs(cond) ++ findArgs(ifBlock) ++ findArgs(elseBlock)
    case WWhile(cond, body) => findArgs(cond) ++ findArgs(body)
    case _                  => Map()
  }.toMap
}
