package wacc.decompiler.backend.map

import Wacc._
import Type._
import scala.collection.mutable

private abstract class Constraint {
  def resolve(t: Type): Type
}

private case class Is(e: WaccExpr, ts: Type*) extends Constraint {
  override def resolve(t: Type): Type =
    ts.find(t <*> _ != TNone).getOrElse(TNone)
}

def typed(stmts: Seq[WaccStmt], assumed: Map[String, Type]): Seq[WaccStmt] = {
  val builder = mutable.ListBuffer[Constraint]()
  stmts.foreach(collect(_, builder))

  resolveConstraints(stmts, builder.result(), assumed)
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
    stmts: Seq[WaccStmt],
    constraints: Seq[Constraint],
    typeMap: Map[String, Type]
): Seq[WaccStmt] = {
  // First pass: Build a map of variable types and required conversions
  val (varTypes, conversionMap) =
    buildTypeAndConversionMaps(constraints, typeMap)

  // Second pass: Transform the AST
  transformStatements(stmts, varTypes, Map.empty)
}

private def buildTypeAndConversionMaps(
    constraints: Seq[Constraint],
    typeMap: Map[String, Type]
): (Map[String, Type], Map[String, String]) = {
  var varTypes = typeMap
  val varConversions = mutable.Map[String, String]()
  var tempVarCounter = 0

  // First pass to collect all variables and their expected types
  for (constraint <- constraints) {
    constraint match {
      case Is(WVar(id), types @ _*) =>
        val expectedType = constraint.resolve(TNone)
        if (expectedType != TNone) {
          varTypes.get(id) match {
            case Some(existingType) =>
              if (existingType != expectedType) {
                // Need type conversion, create a new variable
                val newVarName = s"${id}_conv_$tempVarCounter"
                tempVarCounter += 1
                varConversions.put(id, newVarName)
                varTypes = varTypes + (newVarName -> expectedType)
              }
            case None =>
              varTypes = varTypes + (id -> expectedType)
          }
        }
      case _ => // Ignore other constraints
    }
  }

  (varTypes, varConversions.toMap)
}

private def transformStatements(
    stmts: Seq[WaccStmt],
    varTypes: Map[String, Type],
    conversionMap: Map[String, String]
): Seq[WaccStmt] = {
  var transformedStmts = Seq.empty[WaccStmt]
  val processedConversions = mutable.Set[String]()

  for (stmt <- stmts) {
    val transformed =
      transformStatement(stmt, varTypes, conversionMap, processedConversions)
    transformedStmts = transformedStmts ++ transformed
  }

  transformedStmts
}

private def transformStatement(
    stmt: WaccStmt,
    varTypes: Map[String, Type],
    conversionMap: Map[String, String],
    processedConversions: mutable.Set[String]
): Seq[WaccStmt] = {
  stmt match {
    case WDeclare(t, WVar(id), expr) =>
      Seq(
        WDeclare(
          t,
          WVar(id),
          transformExpression(expr, varTypes, conversionMap)
        )
      )

    case WAsgn(WVar(id), expr) =>
      val transformedExpr = transformExpression(expr, varTypes, conversionMap)
      // Check if var types match
      val expectedType = varTypes.getOrElse(id, TNone)
      val actualType = inferExprType(transformedExpr, mutable.ListBuffer())
      if (
        expectedType != TNone && actualType != TNone && expectedType != actualType
      ) {
        // Create new name
        val newVarName = s"${id}_conv_${processedConversions.size}"
        processedConversions.add(id)
        // Add declaration for the converted variable
        val declaration = WDeclare(
          actualType,
          WVar(newVarName),
          expr
        )
        Seq(declaration)
      } else {
        Seq(WAsgn(WVar(id), transformedExpr))
      }

    case WAsgn(lhs, expr) =>
      Seq(
        WAsgn(
          transformLhs(lhs, varTypes, conversionMap),
          transformExpression(expr, varTypes, conversionMap)
        )
      )

    case WRead(id) =>
      Seq(
        WRead(
          transformExpression(id, varTypes, conversionMap)
            .asInstanceOf[WaccExpr]
        )
      )

    case WReturn(expr) =>
      Seq(WReturn(transformExpression(expr, varTypes, conversionMap)))

    case WExit(expr) =>
      Seq(WExit(transformExpression(expr, varTypes, conversionMap)))

    case WIfElse(cond, ifBlock, elseBlock) =>
      val transformedCond = transformExpression(cond, varTypes, conversionMap)
      // For conditions, we may need to convert int to bool
      val finalCond = varTypes.get(extractVarName(cond)) match {
        case Some(TInt)
            if transformedCond.isInstanceOf[WVar] &&
              varTypes.getOrElse(
                transformedCond.asInstanceOf[WVar].id,
                TInt
              ) == TBool =>
          // Convert int to bool: var != 0
          WNeq(transformedCond, WInt(0))
        case _ => transformedCond
      }

      val transformedIfBlock = ifBlock.flatMap(s =>
        transformStatement(
          s,
          varTypes,
          conversionMap,
          processedConversions.clone()
        )
      )
      val transformedElseBlock = elseBlock.flatMap(s =>
        transformStatement(
          s,
          varTypes,
          conversionMap,
          processedConversions.clone()
        )
      )

      Seq(WIfElse(finalCond, transformedIfBlock, transformedElseBlock))

    case WWhile(cond, body) =>
      val transformedCond = transformExpression(cond, varTypes, conversionMap)
      // For conditions, we may need to convert int to bool
      val finalCond = varTypes.get(extractVarName(cond)) match {
        case Some(TInt)
            if transformedCond.isInstanceOf[WVar] &&
              varTypes.getOrElse(
                transformedCond.asInstanceOf[WVar].id,
                TInt
              ) == TBool =>
          // Convert int to bool: var != 0
          WNeq(transformedCond, WInt(0))
        case _ => transformedCond
      }

      val transformedBody = body.flatMap(s =>
        transformStatement(
          s,
          varTypes,
          conversionMap,
          processedConversions.clone()
        )
      )

      Seq(WWhile(finalCond, transformedBody))

    case WBegin(bodyStmts) =>
      val transformedBody = bodyStmts.flatMap(s =>
        transformStatement(
          s,
          varTypes,
          conversionMap,
          processedConversions.clone()
        )
      )

      Seq(WBegin(transformedBody))

    case WFree(expr) =>
      Seq(WFree(transformExpression(expr, varTypes, conversionMap)))

    case other =>
      Seq(other)
  }
}

private def transformExpression(
    expr: WaccExpr,
    varTypes: Map[String, Type],
    conversionMap: Map[String, String]
): WaccExpr = expr match {
  // Convert constant values if needed
  case WInt(n) if varTypes.getOrElse("_constant_", TInt) == TBool =>
    WBool(n != 0)

  // Convert variables if they have a mapping
  case WVar(id) if conversionMap.contains(id) =>
    WVar(conversionMap(id))

  // Handle complex expressions
  case WAdd(lhs, rhs) =>
    WAdd(
      transformExpression(lhs, varTypes, conversionMap),
      transformExpression(rhs, varTypes, conversionMap)
    )
  case WSub(lhs, rhs) =>
    WSub(
      transformExpression(lhs, varTypes, conversionMap),
      transformExpression(rhs, varTypes, conversionMap)
    )
  case WMul(lhs, rhs) =>
    WMul(
      transformExpression(lhs, varTypes, conversionMap),
      transformExpression(rhs, varTypes, conversionMap)
    )
  case WDiv(lhs, rhs) =>
    WDiv(
      transformExpression(lhs, varTypes, conversionMap),
      transformExpression(rhs, varTypes, conversionMap)
    )
  case WMod(lhs, rhs) =>
    WMod(
      transformExpression(lhs, varTypes, conversionMap),
      transformExpression(rhs, varTypes, conversionMap)
    )
  case WNeg(e) =>
    WNeg(transformExpression(e, varTypes, conversionMap))

  case WEq(lhs, rhs) =>
    WEq(
      transformExpression(lhs, varTypes, conversionMap),
      transformExpression(rhs, varTypes, conversionMap)
    )
  case WNeq(lhs, rhs) =>
    WNeq(
      transformExpression(lhs, varTypes, conversionMap),
      transformExpression(rhs, varTypes, conversionMap)
    )
  case WLt(lhs, rhs) =>
    WLt(
      transformExpression(lhs, varTypes, conversionMap),
      transformExpression(rhs, varTypes, conversionMap)
    )
  case WLte(lhs, rhs) =>
    WLte(
      transformExpression(lhs, varTypes, conversionMap),
      transformExpression(rhs, varTypes, conversionMap)
    )
  case WGt(lhs, rhs) =>
    WGt(
      transformExpression(lhs, varTypes, conversionMap),
      transformExpression(rhs, varTypes, conversionMap)
    )
  case WGte(lhs, rhs) =>
    WGte(
      transformExpression(lhs, varTypes, conversionMap),
      transformExpression(rhs, varTypes, conversionMap)
    )
  case WAnd(lhs, rhs) =>
    WAnd(
      transformExpression(lhs, varTypes, conversionMap),
      transformExpression(rhs, varTypes, conversionMap)
    )
  case WOr(lhs, rhs) =>
    WOr(
      transformExpression(lhs, varTypes, conversionMap),
      transformExpression(rhs, varTypes, conversionMap)
    )
  case WNot(e) =>
    WNot(transformExpression(e, varTypes, conversionMap))

  case WLen(e) =>
    WLen(transformExpression(e, varTypes, conversionMap))
  case WOrd(e) =>
    WOrd(transformExpression(e, varTypes, conversionMap))
  case WChr(e) =>
    WChr(transformExpression(e, varTypes, conversionMap))

  case WArray(elems) =>
    WArray(elems.map(e => transformExpression(e, varTypes, conversionMap)))
  case WArrAccess(arr, index) =>
    WArrAccess(
      transformExpression(arr, varTypes, conversionMap),
      transformExpression(index, varTypes, conversionMap)
    )
  case WPair(fst, snd) =>
    WPair(
      transformExpression(fst, varTypes, conversionMap),
      transformExpression(snd, varTypes, conversionMap)
    )
  case WPairAccess(pair, isFirst) =>
    WPairAccess(transformExpression(pair, varTypes, conversionMap), isFirst)

  case WCall(name, args) =>
    WCall(name, args.map(a => transformExpression(a, varTypes, conversionMap)))

  case other => other
}

private def transformLhs(
    lhs: WaccExpr,
    varTypes: Map[String, Type],
    conversionMap: Map[String, String]
): WaccExpr = lhs match {
  case WVar(id) if conversionMap.contains(id) =>
    WVar(conversionMap(id))
  case WArrAccess(arr, index) =>
    WArrAccess(
      transformExpression(arr, varTypes, conversionMap),
      transformExpression(index, varTypes, conversionMap)
    )
  case WPairAccess(pair, isFirst) =>
    WPairAccess(transformExpression(pair, varTypes, conversionMap), isFirst)
  case other => other
}

private def extractVarName(expr: WaccExpr): String = expr match {
  case WVar(id) => id
  case _        => ""
}

private def convertValue(
    expr: WaccExpr,
    fromType: Type,
    toType: Type
): WaccExpr = (fromType, toType) match {
  case (TInt, TBool) =>
    // Convert int to bool: value != 0
    WNeq(expr, WInt(0))
  case _ => expr
}
