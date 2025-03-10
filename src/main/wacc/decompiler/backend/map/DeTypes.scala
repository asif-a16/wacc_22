package wacc.decompiler.backend.map

import Wacc._
import Type._
import scala.collection.mutable

private abstract class Constraint {
  def resolve(t: Type): Type
}

private case class Is(e: WaccExpr, ts: Type*) extends Constraint {
  override def resolve(t: Type): Type = ts.find(t <*> _ != TNone).getOrElse(TNone)
}

def typed(stmts: Seq[WaccStmt], assumed: Map[String, Type]): Seq[WaccStmt] = {
  val builder = mutable.ListBuffer[Constraint]()
  stmts.foreach(collect(_, builder))

  val types = resolveConstraints(builder.result(), assumed)

  println(types)

  stmts
}

private def collect(
    stmt: WaccStmt,
    builder: mutable.ListBuffer[Constraint]
): Unit = stmt match {
  case WDeclare(t, WVar(id), expr) =>
    builder.addOne(Is(expr, t))
    builder.addOne(Is(WVar(id), t))

  case WAsgn(id @ WVar(_), expr) =>
    builder.addOne(Is(id, inferExprType(expr, builder)))

  case WAsgn(WArrAccess(arr, index), expr) =>
    builder.addOne(Is(index, TInt))
    Is(arr, TArray(inferExprType(expr, builder)))

  case WAsgn(WPairAccess(pair, true), expr) =>
    builder.addOne(Is(pair, TPair(inferExprType(expr, builder), TNone)))

  case WAsgn(WPairAccess(pair, false), expr) =>
    builder.addOne(Is(pair, TPair(TNone, inferExprType(expr, builder))))

  case WRead(id) =>
    builder.addOne(Is(id, TInt, TChar))

  case WReturn(expr) =>
  // TODO: Check if this is correct

  case WExit(expr) =>
    builder.addOne(Is(expr, TInt))

  case WIfElse(cond, ifBlock, elseBlock) =>
    builder.addOne(Is(cond, TBool))
    ifBlock.foreach(collect(_, builder))
    elseBlock.foreach(collect(_, builder))

  case WWhile(cond, body) =>
    builder.addOne(Is(cond, TBool))
    body.foreach(collect(_, builder))

  case WBegin(stmts) =>
    stmts.foreach(collect(_, builder))

  case WFree(expr) =>
    builder.addOne(Is(expr, TPair(TNone, TNone), TArray(TNone)))

  case _ =>
}

private def inferExprType(
    expr: WaccExpr,
    builder: mutable.ListBuffer[Constraint]
): Type = expr match {
  case WInt(_)    => TInt
  case WChar(_)   => TChar
  case WBool(_)   => TBool
  case WString(_) => TString
  case WVar(_)    => TNone // TODO: Infer type from assumed

  case WPair(fst, snd) =>
    TPair(inferExprType(fst, builder), inferExprType(snd, builder))
  case WArray(elems) =>
    TArray(elems.map(inferExprType(_, builder)).headOption.getOrElse(TNone))
  case WArrAccess(arr, _)       => TArray(inferExprType(arr, builder))
  case WPairAccess(pair, true)  => TPair(inferExprType(pair, builder), TNone)
  case WPairAccess(pair, false) => TPair(TNone, inferExprType(pair, builder))

  case WAdd(lhs, rhs) =>
    builder.addOne(Is(lhs, TInt))
    builder.addOne(Is(rhs, TInt))
    TInt
  case WSub(lhs, rhs) =>
    builder.addOne(Is(lhs, TInt))
    builder.addOne(Is(rhs, TInt))
    TInt
  case WMul(lhs, rhs) =>
    builder.addOne(Is(lhs, TInt))
    builder.addOne(Is(rhs, TInt))
    TInt
  case WDiv(lhs, rhs) =>
    builder.addOne(Is(lhs, TInt))
    builder.addOne(Is(rhs, TInt))
    TInt
  case WMod(lhs, rhs) =>
    builder.addOne(Is(lhs, TInt))
    builder.addOne(Is(rhs, TInt))
    TInt
  case WNeg(expr) =>
    builder.addOne(Is(expr, TInt))
    TInt

  case WEq(lhs, rhs) =>
    builder.addOne(Is(lhs, inferExprType(rhs, builder)))
    builder.addOne(Is(rhs, inferExprType(lhs, builder)))
    TBool
  case WNeq(lhs, rhs) =>
    builder.addOne(Is(lhs, inferExprType(rhs, builder)))
    builder.addOne(Is(rhs, inferExprType(lhs, builder)))
    TBool
  case WLt(lhs, rhs) =>
    builder.addOne(Is(lhs, TInt))
    builder.addOne(Is(rhs, TInt))
    TBool
  case WLte(lhs, rhs) =>
    builder.addOne(Is(lhs, TInt))
    builder.addOne(Is(rhs, TInt))
    TBool
  case WGt(lhs, rhs) =>
    builder.addOne(Is(lhs, TInt))
    builder.addOne(Is(rhs, TInt))
    TBool
  case WGte(lhs, rhs) =>
    builder.addOne(Is(lhs, TInt))
    builder.addOne(Is(rhs, TInt))
    TBool
  case WAnd(lhs, rhs) =>
    builder.addOne(Is(lhs, TBool))
    builder.addOne(Is(rhs, TBool))
    TBool
  case WOr(lhs, rhs) =>
    builder.addOne(Is(lhs, TBool))
    builder.addOne(Is(rhs, TBool))
    TBool
  case WNot(expr) =>
    builder.addOne(Is(expr, TBool))
    TBool

  case WLen(expr) =>
    builder.addOne(Is(expr, TArray(TNone)))
    TInt
  case WOrd(expr) =>
    builder.addOne(Is(expr, TChar))
    TInt
  case WChr(expr) =>
    builder.addOne(Is(expr, TInt))
    TChar
  case WCall(_, _) => TNone // TODO: Infer type from assumed
}

private def resolveConstraints(
    constraints: Seq[Constraint],
    typeMap: Map[String, Type]
): Map[String, Type] = {
  var result = typeMap

  for (constraint <- constraints) {
    constraint match {
      case Is(x @ WVar(id), _) =>
        val expectedType =
          constraint.resolve(TNone)
        println(s"Expected type for $id: $expectedType")
        result.get(id) match {
          case Some(existingType) =>
            if (existingType != expectedType && expectedType != TNone) {
              throw new RuntimeException(
                s"Type mismatch for variable $id: expected $expectedType, found $existingType"
              )
            }
          case None =>
            if (expectedType != TNone) {
              result = result + (id -> expectedType)
            }
        }
      case _ =>
    }
  }

  result
}