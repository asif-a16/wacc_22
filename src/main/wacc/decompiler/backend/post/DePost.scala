package wacc.decompiler.backend.post
import scala.collection.mutable

import wacc.decompiler.backend.map._
import wacc.decompiler.backend.map.Wacc._

def postStmts(stmts: Seq[WaccStmt]): Seq[WaccStmt] =
  repeatSimplify(stmts.toList)
  
def optimise(stmts: Seq[WaccStmt]): Seq[WaccStmt] = {
  val declaredVars = extractDeclaredVars(stmts)
  var changed: Boolean = true
  var optimisingInstrs: List[WaccStmt] = stmts.toList

  println()
  println("=============================")
  declaredVars.map { v => println(v)}
  println("=============================")
  println()
  

  @scala.annotation.tailrec
    def processInstructions(
        remaining: List[WaccStmt],
        optimized: mutable.Builder[WaccStmt, List[WaccStmt]]
    ): List[WaccStmt] = {
      remaining match {

        case(WSkip() :: WSkip() :: rest) =>
          changed = true
          processInstructions(rest, optimized += WSkip())

        // case(WDeclare(t, id, expr) :: rest) =>
        //   val isUsed = usedInStmts(id.asInstanceOf[WVar], rest)
        //   println(s"Variable $id is used: $isUsed")
        //   if (usedInStmts(id.asInstanceOf[WVar], rest)) {
        //     processInstructions(rest, optimized += WDeclare(t, id, expr))
        //   } else {
        //     processInstructions(rest, optimized)
        //   }

        case (instr :: rest) =>
          processInstructions(rest, optimized += instr)

        case _ =>
          optimized.result()
      }
  }

  while (changed) {
    changed = false
    
    optimisingInstrs = processInstructions(optimisingInstrs, List.newBuilder)
  }

  optimisingInstrs.asInstanceOf[Seq[WaccStmt]]
}

def extractDeclaredVars(stmts: Seq[WaccStmt]): Set[WVar] = {
  stmts.collect {
    case WDeclare(_, variable: WVar, _) => variable
  }.toSet
}

def usedInStmts(id: WVar, rest: Seq[WaccStmt]): Boolean = {
  rest.foreach { stmt =>

    if (stmt.isInstanceOf[WaccExpr] && usedInExpr(id, stmt.asInstanceOf[WaccExpr])) {
      return true
    }
  }
  false
}

def usedInExpr(id: WVar, rest: WaccExpr): Boolean = {
  rest match {

    case WPair(fst, snd) => 
      if (fst == id || snd == id) {
        return true
      }

    case WAdd(l, s) => 
      if (l == id || s == id) {
        return true
      }

    case WSub(l, s) => 
      if (l == id || s == id) {
        return true
      }

    case WMul(l, s) => 
      if (l == id || s == id) {
        return true
      }

    case WDiv(l, s) => 
      if (l == id || s == id) {
        return true
      }

    case WMod(l, s) => 
      if (l == id || s == id) {
        return true
      }

    case WEq(l, s) => 
      if (l == id || s == id) {
        return true
      }

    case WNeq(l, s) => 
      if (l == id || s == id) {
        return true
      }

    case WLt(l, s) => 
      if (l == id || s == id) {
        return true
      }

    case WLte(l, s) => 
      if (l == id || s == id) {
        return true
      }

    case WGt(l, s) => 
      if (l == id || s == id) {
        return true
      }

    case WGte(l, s) => 
      if (l == id || s == id) {
        return true
      }

    case WAnd(l, s) => 
      if (l == id || s == id) {
        return true
      }

    case WOr(l, s) => 
      if (l == id || s == id) {
        return true
      }

    case WNeg(expr) => 
      if (expr == id) {
        return true
      }

    case WNot(expr) => 
      if (expr == id) {
        return true
      }

    case WLen(expr) => 
      if (expr == id) {
        return true
      }

    case WOrd(expr) => 
      if (expr == id) {
        return true
      }

    case WChr(expr) => 
      if (expr == id) {
        return true
      }

    case WEmpty() => 
      false

    case WInt(_) => 
      false

    case WBool(_) => 
      false

    case WChar(_) => 
      false

    case WString(_) => 
      false

    case x @ WVar(variable) => 
      if (x == id) {
        return true
      }

    case WNull() => 
      false

    case WArray(elements) => 
      elements.exists(e => usedInExpr(id, e))

    case WArrAccess(array, index) => 
      if (usedInExpr(id, array) || usedInExpr(id, index)) {
        return true
      }

    case WPairAccess(pair, _) => 
      if (usedInExpr(id, pair)) {
        return true
      }

    case WCall(_, args) => 
      args.exists(arg => usedInExpr(id, arg))
  }
  false
}
