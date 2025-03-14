package wacc.decompiler.backend.post
import scala.collection.mutable

import wacc.decompiler.backend.map._
import wacc.decompiler.backend.map.Wacc._

import scala.language.implicitConversions

def postStmts(stmts: Seq[WaccStmt]): Seq[WaccStmt] =
  repeatSimplify(stmts.toList)

def optimise(stmts: Seq[WaccStmt]): Seq[WaccStmt] = {
  var changed: Boolean = true
  var optimisingInstrs: List[WaccStmt] = stmts.toList
  val unusedVars: mutable.Set[WVar] = mutable.Set(WVar("rsp"))

  def processInstructions(
      remaining: List[WaccStmt],
      optimized: mutable.Builder[WaccStmt, List[WaccStmt]]
  ): List[WaccStmt] = {
    remaining match {

      case (WPrint(ty, expr) :: WPrintln(_, x: WString) :: rest)
          if x.value == "" =>
        processInstructions(rest, optimized += WPrintln(ty, expr))

      case (WSkip() :: rest) =>
        changed = true
        processInstructions(rest, optimized)

      case (WIfElse(
            cond: WaccExpr,
            ifBlock: Seq[WaccStmt],
            elseBlock: Seq[WaccStmt]
          ) :: rest) =>
        val newIfBlock = processInstructions(ifBlock.toList, List.newBuilder)
        val newElseBlock =
          processInstructions(elseBlock.toList, List.newBuilder)

        if (newIfBlock.isEmpty && newElseBlock.isEmpty) {
          changed = true
          processInstructions(rest, optimized)
        } else if (newIfBlock.isEmpty) {
          changed = true
          processInstructions(
            rest,
            optimized += WIfElse(cond, Seq(WSkip()), newElseBlock)
          )
        } else if (newElseBlock.isEmpty) {
          changed = true
          processInstructions(
            rest,
            optimized += WIfElse(cond, newIfBlock, Seq(WSkip()))
          )
        } else {
          processInstructions(
            rest,
            optimized += WIfElse(cond, newIfBlock, newElseBlock)
          )
        }

      case (WWhile(cond: WaccExpr, body: Seq[WaccStmt]) :: rest) =>
        val newBody = processInstructions(body.toList, List.newBuilder)

        if (newBody.isEmpty) {
          changed = true
          processInstructions(rest, optimized)
        } else {
          processInstructions(rest, optimized += WWhile(cond, newBody))
        }

      // Id could be of type WArrAccess
      case (WAsgn(id, expr) :: rest) if (id.isInstanceOf[WVar]) =>
        if (unusedVars.contains(id.asInstanceOf[WVar])) {
          changed = true
          processInstructions(rest, optimized)
        } else {
          processInstructions(rest, optimized += WAsgn(id, expr))
        }

      case (WDeclare(t, id, expr) :: rest) =>
        val isUsed = usedInStmts(id.asInstanceOf[WVar], rest)
        // println(s"Variable $id is used: $isUsed")
        if (usedInStmts(id.asInstanceOf[WVar], rest)) {
          processInstructions(rest, optimized += WDeclare(t, id, expr))
        } else {
          changed = true
          unusedVars += id.asInstanceOf[WVar]
          processInstructions(rest, optimized)
        }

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
  stmts.collect { case WDeclare(_, variable: WVar, _) =>
    variable
  }.toSet
}

def usedInStmts(id: WVar, rest: Seq[WaccStmt]): Boolean = {
  val allResults = rest.collect { stmt =>
    stmt match {
      case WDeclare(_, _, expr) => usedInExpr(id, expr)
      case WAsgn(_, expr)       => usedInExpr(id, expr)
      case WRead(_, _, _)       => false
      case WPrint(_, expr)      => usedInExpr(id, expr)
      case WPrintln(_, expr)    => usedInExpr(id, expr)
      case WReturn(expr)        => usedInExpr(id, expr)
      case WExit(expr)          => usedInExpr(id, expr)
      case WIfElse(cond, ifBlock, elseBlock) =>
        usedInExpr(id, cond) || usedInStmts(id, ifBlock) || usedInStmts(
          id,
          elseBlock
        )
      case WWhile(cond, body) =>
        usedInExpr(id, cond) || usedInStmts(id, body)
      case WBegin(stmts) => usedInStmts(id, stmts)
      case WFree(expr)   => usedInExpr(id, expr)
      case WSkip()       => false
    }
  }
  return allResults.exists(_ == true)
}

def usedInExpr(id: WVar, expr: WaccExpr): Boolean = {
  expr match {
    case WVar(variable)       => variable == id.id
    case WPair(fst, snd)      => usedInExpr(id, fst) || usedInExpr(id, snd)
    case WAdd(l, s)           => usedInExpr(id, l) || usedInExpr(id, s)
    case WSub(l, s)           => usedInExpr(id, l) || usedInExpr(id, s)
    case WMul(l, s)           => usedInExpr(id, l) || usedInExpr(id, s)
    case WDiv(l, s)           => usedInExpr(id, l) || usedInExpr(id, s)
    case WMod(l, s)           => usedInExpr(id, l) || usedInExpr(id, s)
    case WEq(l, s)            => usedInExpr(id, l) || usedInExpr(id, s)
    case WNeq(l, s)           => usedInExpr(id, l) || usedInExpr(id, s)
    case WLt(l, s)            => usedInExpr(id, l) || usedInExpr(id, s)
    case WLte(l, s)           => usedInExpr(id, l) || usedInExpr(id, s)
    case WGt(l, s)            => usedInExpr(id, l) || usedInExpr(id, s)
    case WGte(l, s)           => usedInExpr(id, l) || usedInExpr(id, s)
    case WAnd(l, s)           => usedInExpr(id, l) || usedInExpr(id, s)
    case WOr(l, s)            => usedInExpr(id, l) || usedInExpr(id, s)
    case WNeg(e)              => usedInExpr(id, e)
    case WNot(e)              => usedInExpr(id, e)
    case WLen(e)              => usedInExpr(id, e)
    case WOrd(e)              => usedInExpr(id, e)
    case WChr(e)              => usedInExpr(id, e)
    case WEmpty()             => false
    case WInt(_)              => false
    case WBool(_)             => false
    case WChar(_)             => false
    case WString(_)           => false
    case WNull()              => false
    case WArray(elems)        => elems.exists(usedInExpr(id, _))
    case WArrAccess(arr, idx) => usedInExpr(id, arr) || usedInExpr(id, idx)
    case WPairAccess(pair, _) => usedInExpr(id, pair)
    case WCall(_, args)       => args.exists(arg => usedInExpr(id, arg._3))
  }
}
