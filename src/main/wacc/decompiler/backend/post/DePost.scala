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
  val unusedVars: mutable.Set[WVar] = mutable.Set()

  // println()
  // println("=============================")
  // declaredVars.map { v => println(v)}
  // println("=============================")
  // println()
  

  @scala.annotation.tailrec
    def processInstructions(
        remaining: List[WaccStmt],
        optimized: mutable.Builder[WaccStmt, List[WaccStmt]]
    ): List[WaccStmt] = {
      remaining match {

        case(WSkip() :: rest) =>
          changed = true
          processInstructions(rest, optimized)

        // case (WAsgn(id, expr) :: rest) =>
        //   if (unusedVars.contains(id.asInstanceOf[WVar])) {
        //     changed = true
        //     processInstructions(rest, optimized)
        //   } else {
        //     processInstructions(rest, optimized += WAsgn(id, expr))
        //   }

        // case(WDeclare(t, id, expr) :: rest) =>
        //   val isUsed = usedInStmts(id.asInstanceOf[WVar], rest)
        //   println(s"Variable $id is used: $isUsed")
        //   if (usedInStmts(id.asInstanceOf[WVar], rest)) {
        //     processInstructions(rest, optimized += WDeclare(t, id, expr))
        //   } else {
        //     changed = true
        //     unusedVars += id.asInstanceOf[WVar]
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
  val allResults = rest.collect { stmt =>
    stmt match {
      case WDeclare(_, _, expr) => usedInExpr(id, expr)
      case WAsgn(_, expr) => usedInExpr(id, expr)
      case WRead(_, _, _) => false
      case WPrint(_, expr) => usedInExpr(id, expr)
      case WPrintln(_, expr) => usedInExpr(id, expr)
      case WReturn(expr) => usedInExpr(id, expr)
      case WExit(expr) => usedInExpr(id, expr)
      case WIfElse(cond, ifBlock, elseBlock) =>
        usedInExpr(id, cond) || usedInStmts(id, ifBlock) || usedInStmts(id, elseBlock)
      case WWhile(cond, body) =>
        usedInExpr(id, cond) || usedInStmts(id, body)
      case WBegin(stmts) => usedInStmts(id, stmts)
      case WFree(expr) => usedInExpr(id, expr)
      case WSkip() => false
    }
  }
  return allResults.exists(_ == true)
}

def usedInExpr(id: WVar, expr: WaccExpr): Boolean = {
  expr match {
    case WVar(variable) => 
      if (variable == id.id) {
        return true
      }
    case WPair(fst, snd) => 
      if (usedInExpr(id, fst) || usedInExpr(id, snd)) {
        return true
      }
    case WAdd(l, s) => 
      if (usedInExpr(id, l) || usedInExpr(id, s)) {
        return true
      }
    case WSub(l, s) => 
      if (usedInExpr(id, l) || usedInExpr(id, s)) {
        return true
      }
    case WMul(l, s) => 
      if (usedInExpr(id, l) || usedInExpr(id, s)) {
        return true
      }
    case WDiv(l, s) => 
      if (usedInExpr(id, l) || usedInExpr(id, s)) {
        return true
      }
    case WMod(l, s) => 
      if (usedInExpr(id, l) || usedInExpr(id, s)) {
        return true
      }
    case WEq(l, s) => 
      if (usedInExpr(id, l) || usedInExpr(id, s)) {
        return true
      }
    case WNeq(l, s) => 
      if (usedInExpr(id, l) || usedInExpr(id, s)) {
        return true
      }
    case WLt(l, s) => 
      if (usedInExpr(id, l) || usedInExpr(id, s)) {
        return true
      }
    case WLte(l, s) => 
      if (usedInExpr(id, l) || usedInExpr(id, s)) {
        return true
      }
    case WGt(l, s) => 
      if (usedInExpr(id, l) || usedInExpr(id, s)) {
        return true
      }
    case WGte(l, s) => 
      if (usedInExpr(id, l) || usedInExpr(id, s)) {
        return true
      }
    case WAnd(l, s) => 
      if (usedInExpr(id, l) || usedInExpr(id, s)) {
        return true
      }
    case WOr(l, s) => 
      if (usedInExpr(id, l) || usedInExpr(id, s)) {
        return true
      }
    case WNeg(e) => 
      if (usedInExpr(id, e)) {
        return true
      }
    case WNot(e) => 
      if (usedInExpr(id, e)) {
        return true
      }
    case WLen(e) => 
      if (usedInExpr(id, e)) {
        return true
      }
    case WOrd(e) => 
      if (usedInExpr(id, e)) {
        return true
      }
    case WChr(e) => 
      if (usedInExpr(id, e)) {
        return true
      }
    case WEmpty() => false
    case WInt(_) => false
    case WBool(_) => false
    case WChar(_) => false
    case WString(_) => false
    case WNull() => false
    case WArray(elems) => 
      elems.exists(usedInExpr(id, _))
    case WArrAccess(arr, idx) => 
      if (usedInExpr(id, arr) || usedInExpr(id, idx)) {
        return true
      }
    case WPairAccess(pair, _) => 
      if (usedInExpr(id, pair)) {
        return true
      }
    case WCall(_, args) => 
      args.exists(arg => usedInExpr(id, arg._3))
  }
  false
}
