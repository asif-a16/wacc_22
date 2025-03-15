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
  val lastAssigned: mutable.Map[WVar, WaccExpr] = mutable.Map()

  def isDuplicateAssignment(id: WVar, expr: WaccExpr): Boolean = {
    lastAssigned.get(id) match {
      case Some(lastExpr) if lastExpr == expr => true
      case _ =>
        lastAssigned(id) = expr
        false
    }
  }

  def processInstructions(
      remaining: List[WaccStmt],
      optimized: mutable.Builder[WaccStmt, List[WaccStmt]]
  ): List[WaccStmt] = {
    remaining match {

      // case (WAsgn(id, expr) :: rest) if isDuplicateAssignment(id.asInstanceOf[WVar], expr) =>
      //   changed = true
      //   processInstructions(rest, optimized)

      case (WPrint(ty, expr) :: WPrintln(_, x: WString) :: rest) if x.value == "" =>
        changed = true
        processInstructions(rest, optimized += WPrintln(ty, expr))

      case(WSkip() :: rest) =>
        changed = true
        processInstructions(rest, optimized)

      case(WIfElse(cond: WaccExpr, ifBlock: Seq[WaccStmt], elseBlock: Seq[WaccStmt]) :: rest) =>
        val newIfBlock = processInstructions(ifBlock.toList, List.newBuilder)
        val newElseBlock = processInstructions(elseBlock.toList, List.newBuilder)

        if (newIfBlock.isEmpty && newElseBlock.isEmpty) {
          changed = true
          processInstructions(rest, optimized)
        } else if (newIfBlock.isEmpty) {
          changed = true
          processInstructions(rest, optimized += WIfElse(cond, Seq(WSkip()), newElseBlock))
        } else if (newElseBlock.isEmpty) {
          changed = true
          processInstructions(rest, optimized += WIfElse(cond, newIfBlock, Seq(WSkip())))
        } else {
          processInstructions(rest, optimized += WIfElse(cond, newIfBlock, newElseBlock))
        }

      case (WWhile(cond: WaccExpr, body: Seq[WaccStmt]) :: rest) =>
        val newBody = processInstructions(body.toList, List.newBuilder)

        if (newBody.isEmpty) {
          changed = true
          processInstructions(rest, optimized)
        } else {
          processInstructions(rest, optimized += WWhile(cond, newBody))
        }

      case (WAsgn(id, expr) :: rest)
       if (expr.isInstanceOf[WVar] && 
       id.isInstanceOf[WVar] && 
       id.asInstanceOf[WVar] == expr.asInstanceOf[WVar]) =>
        changed = true
        processInstructions(rest, optimized)

      // Id could be of type WArrAccess
      case (WAsgn(id, expr) :: rest) if (id.isInstanceOf[WVar]) =>
        if (unusedVars.contains(id.asInstanceOf[WVar])) {
          changed = true
          processInstructions(rest, optimized)
        } else {
          processInstructions(rest, optimized += WAsgn(id, expr))
        }

      case(WDeclare(t, id, expr) :: rest) =>
        val isUsed = usedInStmts(id.asInstanceOf[WVar], rest)
        // println(s"Variable $id is used: $isUsed")
        if (isUsed) {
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
    val propagatedInstrs = ConstantPropagation(optimisingInstrs).toList
    
    optimisingInstrs = processInstructions(propagatedInstrs, List.newBuilder)
  }

  optimisingInstrs.asInstanceOf[Seq[WaccStmt]]
}

object ConstantPropagation {
  private var isInWhile: Boolean = false

  def apply(stmts: Seq[WaccStmt]): Seq[WaccStmt] = {
    val constants = mutable.Map[WVar, WaccExpr]()

    def propagateExpr(expr: WaccExpr): WaccExpr = {
      expr match {
        case WVar(variable) if constants.contains(WVar(variable)) =>
          constants(WVar(variable))
        case WInt(value) => WInt(value) // Propagate WInt as is
        case WPair(fst, snd) => WPair(propagateExpr(fst), propagateExpr(snd))
        case WAdd(WInt(l), WInt(s)) => WInt(l + s)
        case WAdd(l, s) => WAdd(propagateExpr(l), propagateExpr(s))
        case WSub(WInt(l), WInt(s)) => WInt(l - s)
        case WSub(l, s) => WSub(propagateExpr(l), propagateExpr(s))
        case WMul(l, s) => WMul(propagateExpr(l), propagateExpr(s))
        case WDiv(l, s) => WDiv(propagateExpr(l), propagateExpr(s))
        case WMod(l, s) => WMod(propagateExpr(l), propagateExpr(s))
        case WEq(l, s) => WEq(propagateExpr(l), propagateExpr(s))
        case WNeq(l, s) => WNeq(propagateExpr(l), propagateExpr(s))
        case WLt(l, s) => WLt(propagateExpr(l), propagateExpr(s))
        case WLte(l, s) => WLte(propagateExpr(l), propagateExpr(s))
        case WGt(l, s) => WGt(propagateExpr(l), propagateExpr(s))
        case WGte(l, s) => WGte(propagateExpr(l), propagateExpr(s))
        case WAnd(l, s) => WAnd(propagateExpr(l), propagateExpr(s))
        case WOr(l, s) => WOr(propagateExpr(l), propagateExpr(s))
        case WNeg(e) => WNeg(propagateExpr(e))
        case WNot(e) => WNot(propagateExpr(e))
        case WLen(e) => WLen(propagateExpr(e))
        case WOrd(e) => WOrd(propagateExpr(e))
        case WChr(e) => WChr(propagateExpr(e))
        case WArray(elems) => WArray(elems.map(propagateExpr))
        case WArrAccess(arr, idx) => WArrAccess(propagateExpr(arr), propagateExpr(idx))
        case WPairAccess(pair, idx) => WPairAccess(propagateExpr(pair), idx)
        case WCall(name, args) => WCall(name, args.map { case (t, n, e) => (t, n, propagateExpr(e)) })
        case _ => expr
      }
    }

    def propagateStmts(stmts: Seq[WaccStmt]): Seq[WaccStmt] = {
      stmts.map {
        case WDeclare(t, id, expr) if !expr.isInstanceOf[WArray] && !expr.isInstanceOf[WCall] =>
          if (expr.isInstanceOf[WCall]) {
            val ident = id.asInstanceOf[WVar]
            constants(ident) = WVar(ident.id)
            WDeclare(t, id, propagateExpr(expr))
          } else {
            constants(id.asInstanceOf[WVar]) = expr
            WDeclare(t, id, propagateExpr(expr))
          }

        case WAsgn(id, expr) if !expr.isInstanceOf[WArray] =>
          val propagatedExpr = propagateExpr(expr)
          if (expr.isInstanceOf[WCall]) {
            val ident = id.asInstanceOf[WVar]
            constants(ident) = WVar(ident.id)
            WAsgn(id, propagatedExpr)
          } else {
            val ident = id.asInstanceOf[WVar]
            propagatedExpr match {
              case WAdd(WVar(variable), WInt(value)) if variable == ident.id && constants.contains(ident) =>
                constants(ident) = WInt(constants(ident).asInstanceOf[WInt].value + value)
              case WSub(WVar(variable), WInt(value)) if variable == ident.id && constants.contains(ident) =>
                constants(ident) = WInt(constants(ident).asInstanceOf[WInt].value - value)
              case _ =>
                constants(ident) = propagatedExpr
            }
            WAsgn(id, propagatedExpr)
          }

        case WRead(ty, id, deflt) if id.isInstanceOf[WVar] =>
          val ident = id.asInstanceOf[WVar]
          constants(ident) = WVar(ident.id)
          WRead(ty, id, deflt)

        case WIfElse(cond, ifBlock, elseBlock) =>
          WIfElse(propagateExpr(cond), propagateStmts(ifBlock), propagateStmts(elseBlock))
        case WWhile(cond, body) =>
          val previousIsInWhile = isInWhile
          isInWhile = true
          val result = WWhile(cond, propagateStmts(body))
          isInWhile = previousIsInWhile
          result
        case WBegin(stmts) =>
          WBegin(propagateStmts(stmts))
        case WPrint(ty, expr) =>
          WPrint(ty, propagateExpr(expr))
        case WPrintln(ty, expr) =>
          WPrintln(ty, propagateExpr(expr))
        case WReturn(expr) =>
          WReturn(propagateExpr(expr))
        case WExit(expr) =>
          WExit(propagateExpr(expr))
        case WFree(expr) =>
          WFree(propagateExpr(expr))
        case other => other
      }
    }

    propagateStmts(stmts)
  }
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
      case WRead(_, expr, _) => usedInExpr(id, expr)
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
    case WVar(variable) => variable == id.id
    case WPair(fst, snd) => usedInExpr(id, fst) || usedInExpr(id, snd)
    case WAdd(l, s) => usedInExpr(id, l) || usedInExpr(id, s)
    case WSub(l, s) => usedInExpr(id, l) || usedInExpr(id, s)
    case WMul(l, s) => usedInExpr(id, l) || usedInExpr(id, s)
    case WDiv(l, s) => usedInExpr(id, l) || usedInExpr(id, s)
    case WMod(l, s) => usedInExpr(id, l) || usedInExpr(id, s)
    case WEq(l, s) => usedInExpr(id, l) || usedInExpr(id, s)
    case WNeq(l, s) => usedInExpr(id, l) || usedInExpr(id, s)
    case WLt(l, s) => usedInExpr(id, l) || usedInExpr(id, s)
    case WLte(l, s) => usedInExpr(id, l) || usedInExpr(id, s)
    case WGt(l, s) => usedInExpr(id, l) || usedInExpr(id, s)
    case WGte(l, s) => usedInExpr(id, l) || usedInExpr(id, s)
    case WAnd(l, s) => usedInExpr(id, l) || usedInExpr(id, s)
    case WOr(l, s) => usedInExpr(id, l) || usedInExpr(id, s)
    case WNeg(e) => usedInExpr(id, e)
    case WNot(e) => usedInExpr(id, e)
    case WLen(e) => usedInExpr(id, e)
    case WOrd(e) => usedInExpr(id, e)
    case WChr(e) => usedInExpr(id, e)
    case WEmpty() => false
    case WInt(_) => false
    case WBool(_) => false
    case WChar(_) => false
    case WString(_) => false
    case WNull() => false
    case WArray(elems) => elems.exists(usedInExpr(id, _))
    case WArrAccess(arr, idx) => usedInExpr(id, arr) || usedInExpr(id, idx)
    case WPairAccess(pair, _) => usedInExpr(id, pair)
    case WCall(_, args) => args.exists(arg => usedInExpr(id, arg._3))
  }
}
