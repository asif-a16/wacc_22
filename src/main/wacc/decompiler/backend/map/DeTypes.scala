package wacc.decompiler.backend.map

import Wacc._
import Type._
import scala.collection.mutable

private abstract class Constraint {
  def resolve(t: Type): Type
}

private case class Is(e: WaccExpr, ts: Type*) extends Constraint {
  override def resolve(t: Type): Type =
    ts.find(x => (t <*> x).isSome).getOrElse(TNone)
}

private case class SameType(lhs: WaccExpr, rhs: WaccExpr) extends Constraint {
  override def resolve(t: Type): Type = TNone
}

def typed(stmts: Seq[WaccStmt], assumed: Map[String, Type]): Seq[WaccStmt] = {
  val builder = mutable.ListBuffer[Constraint]()
  stmts.foreach(collect(_, builder, assumed))

  resolveConstraints(stmts, builder.result(), assumed)
}

private def collect(
    stmt: WaccStmt,
    builder: mutable.ListBuffer[Constraint],
    varTypes: Map[String, Type]
): Unit = stmt match {
  case WDeclare(t, WVar(id), expr) =>
    builder.addOne(Is(expr, t))
    builder.addOne(Is(WVar(id), t))

  case WAsgn(id @ WVar(_), expr) =>
    builder.addOne(SameType(id, expr))
    builder.addOne(Is(id, inferExprType(expr, builder, varTypes)))

  case WAsgn(WArrAccess(arr, index), expr) =>
    builder.addOne(Is(index, TInt))
    Is(arr, TArray(inferExprType(expr, builder, varTypes)))

  case WAsgn(WPairAccess(pair, true), expr) =>
    builder.addOne(
      Is(pair, TPair(inferExprType(expr, builder, varTypes), TNone))
    )

  case WAsgn(WPairAccess(pair, false), expr) =>
    builder.addOne(
      Is(pair, TPair(TNone, inferExprType(expr, builder, varTypes)))
    )

  case WRead(t, id) =>
    builder.addOne(Is(id, t))

  case WPrint(t, expr) =>
    builder.addOne(Is(expr, t))

  case WPrintln(t, expr) =>
    builder.addOne(Is(expr, t))

  case WReturn(expr) =>
  // TODO: Check if this is correct

  case WExit(expr) =>
    builder.addOne(Is(expr, TInt))

  case WIfElse(cond, ifBlock, elseBlock) =>
    builder.addOne(Is(cond, TBool))
    ifBlock.foreach(collect(_, builder, varTypes))
    elseBlock.foreach(collect(_, builder, varTypes))

  case WWhile(cond, body) =>
    builder.addOne(Is(cond, TBool))
    body.foreach(collect(_, builder, varTypes))

  case WBegin(stmts) =>
    stmts.foreach(collect(_, builder, varTypes))

  case WFree(expr) =>
    builder.addOne(Is(expr, TPair(TNone, TNone), TArray(TNone)))

  case _ =>
}

private def inferExprType(
    expr: WaccExpr,
    builder: mutable.ListBuffer[Constraint],
    varTypes: Map[String, Type]
): Type = expr match {
  case WEmpty()   => TMalleable
  case WInt(_)    => TInt
  case WChar(_)   => TChar
  case WBool(_)   => TBool
  case WString(_) => TString
  case WVar(id)   => varTypes.getOrElse(id, TNone)
  case WNull()    => TPair(TNone, TNone)

  case WPair(fst, snd) =>
    TPair(
      inferExprType(fst, builder, varTypes),
      inferExprType(snd, builder, varTypes)
    )
  case WArray(elems) =>
    TArray(
      elems.map(inferExprType(_, builder, varTypes)).headOption.getOrElse(TNone)
    )
  case WArrAccess(arr, _) =>
    val arrayType = inferExprType(arr, builder, varTypes)
    arrayType match {
      case TArray(elemType) => elemType
      case _                => TNone
    }
  case WPairAccess(pair, true) =>
    val pairType = inferExprType(pair, builder, varTypes)
    pairType match {
      case TPair(fst, _) => fst
      case _             => TNone
    }
  case WPairAccess(pair, false) =>
    val pairType = inferExprType(pair, builder, varTypes)
    pairType match {
      case TPair(_, snd) => snd
      case _             => TNone
    }

  // Arithmetic operations - allow mixing int and char
  case WAdd(lhs, rhs) =>
    val lhsType = inferExprType(lhs, builder, varTypes)
    val rhsType = inferExprType(rhs, builder, varTypes)
    (lhsType, rhsType) match {
      case (TInt, TInt)   => TInt
      case (TChar, TChar) => TChar
      case (TInt, TChar)  => TInt
      case (TChar, TInt)  => TInt
      case _ =>
        builder.addOne(Is(lhs, TInt, TChar))
        builder.addOne(Is(rhs, TInt, TChar))
        TInt
    }
  case WSub(lhs, rhs) =>
    val lhsType = inferExprType(lhs, builder, varTypes)
    val rhsType = inferExprType(rhs, builder, varTypes)
    (lhsType, rhsType) match {
      case (TInt, TInt)   => TInt
      case (TChar, TChar) => TInt
      case (TInt, TChar)  => TInt
      case (TChar, TInt)  => TInt
      case _ =>
        builder.addOne(Is(lhs, TInt, TChar))
        builder.addOne(Is(rhs, TInt, TChar))
        TInt
    }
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

  // Comparison operations - allow mixing int and char
  case WEq(lhs, rhs) =>
    val lhsType = inferExprType(lhs, builder, varTypes)
    val rhsType = inferExprType(rhs, builder, varTypes)
    if (
      lhsType == TInt && rhsType == TChar || lhsType == TChar && rhsType == TInt
    ) {
      // Allow comparison between int and char
    } else {
      builder.addOne(Is(lhs, inferExprType(rhs, builder, varTypes)))
      builder.addOne(Is(rhs, inferExprType(lhs, builder, varTypes)))
    }
    TBool
  case WNeq(lhs, rhs) =>
    val lhsType = inferExprType(lhs, builder, varTypes)
    val rhsType = inferExprType(rhs, builder, varTypes)
    if (
      lhsType == TInt && rhsType == TChar || lhsType == TChar && rhsType == TInt
    ) {
      // Allow comparison between int and char
    } else {
      builder.addOne(Is(lhs, inferExprType(rhs, builder, varTypes)))
      builder.addOne(Is(rhs, inferExprType(lhs, builder, varTypes)))
    }
    TBool
  case WLt(lhs, rhs) =>
    val lhsType = inferExprType(lhs, builder, varTypes)
    val rhsType = inferExprType(rhs, builder, varTypes)
    if (lhsType == TInt || lhsType == TChar) {
      if (rhsType == TInt || rhsType == TChar) {
        // Allow comparison between int and char
      } else {
        builder.addOne(Is(rhs, TInt, TChar))
      }
    } else {
      builder.addOne(Is(lhs, TInt, TChar))
      if (rhsType != TInt && rhsType != TChar) {
        builder.addOne(Is(rhs, TInt, TChar))
      }
    }
    TBool
  case WLte(lhs, rhs) =>
    val lhsType = inferExprType(lhs, builder, varTypes)
    val rhsType = inferExprType(rhs, builder, varTypes)
    if (lhsType == TInt || lhsType == TChar) {
      if (rhsType == TInt || rhsType == TChar) {
        // Allow comparison between int and char
      } else {
        builder.addOne(Is(rhs, TInt, TChar))
      }
    } else {
      builder.addOne(Is(lhs, TInt, TChar))
      if (rhsType != TInt && rhsType != TChar) {
        builder.addOne(Is(rhs, TInt, TChar))
      }
    }
    TBool
  case WGt(lhs, rhs) =>
    val lhsType = inferExprType(lhs, builder, varTypes)
    val rhsType = inferExprType(rhs, builder, varTypes)
    if (lhsType == TInt || lhsType == TChar) {
      if (rhsType == TInt || rhsType == TChar) {
        // Allow comparison between int and char
      } else {
        builder.addOne(Is(rhs, TInt, TChar))
      }
    } else {
      builder.addOne(Is(lhs, TInt, TChar))
      if (rhsType != TInt && rhsType != TChar) {
        builder.addOne(Is(rhs, TInt, TChar))
      }
    }
    TBool
  case WGte(lhs, rhs) =>
    val lhsType = inferExprType(lhs, builder, varTypes)
    val rhsType = inferExprType(rhs, builder, varTypes)
    if (lhsType == TInt || lhsType == TChar) {
      if (rhsType == TInt || rhsType == TChar) {
        // Allow comparison between int and char
      } else {
        builder.addOne(Is(rhs, TInt, TChar))
      }
    } else {
      builder.addOne(Is(lhs, TInt, TChar))
      if (rhsType != TInt && rhsType != TChar) {
        builder.addOne(Is(rhs, TInt, TChar))
      }
    }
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
    // Allow int or char for ord
    val exprType = inferExprType(expr, builder, varTypes)
    if (exprType != TChar && exprType != TInt) {
      builder.addOne(Is(expr, TChar, TInt))
    }
    TInt
  case WChr(expr) =>
    // Allow int or char for chr
    val exprType = inferExprType(expr, builder, varTypes)
    if (exprType != TInt && exprType != TChar) {
      builder.addOne(Is(expr, TInt, TChar))
    }
    TChar
  case WCall(_, _) => TNone // TODO: Infer type from assumed
}

private def resolveConstraints(
    stmts: Seq[WaccStmt],
    constraints: Seq[Constraint],
    typeMap: Map[String, Type]
): Seq[WaccStmt] = {
  // First pass: Build a map of variable types and required conversions
  val varTypes = buildTypeMap(constraints, typeMap)

  // Second pass: Transform the AST
  transformStatements(stmts, varTypes, Map.empty)
}

private def buildTypeMap(
    constraints: Seq[Constraint],
    typeMap: Map[String, Type]
): Map[String, Type] = {
  var varTypes = typeMap
  var sameMap = Map.empty[String, String]
  var tempVarCounter = 0

  // First pass to collect all variables and their expected types
  for (constraint <- constraints) {
    constraint match {
      case Is(WVar(id), types @ _*) =>
        val expectedType = constraint.resolve(TNone)
        if (expectedType.isSome) {
          varTypes.get(id) match {
            case Some(existingType) =>
              if (existingType != expectedType) {
                // Need type conversion, create a new variable
                val newVarName = s"${id}_conv_$tempVarCounter"
                tempVarCounter += 1
                varTypes = varTypes + (newVarName -> expectedType)
              }
            case None =>
              varTypes = varTypes + (id -> expectedType)
          }
        }
      case SameType(WVar(x), WVar(y)) =>
        sameMap = sameMap + (x -> y)

      case _ => // Ignore other constraints
    }
  }

  // Apply samemap
  for ((x, y) <- sameMap) {
    varTypes.get(x) match {
      case Some(t) => varTypes = varTypes + (y -> t)
      case None    => ()
    }
    varTypes.get(y) match {
      case Some(t) => varTypes = varTypes + (x -> t)
      case None    => ()
    }
  }

  varTypes
}

private def transformStatements(
    stmts: Seq[WaccStmt],
    varTypes: Map[String, Type],
    conversionMap: Map[String, List[String]]
): Seq[WaccStmt] = {
  var transformedStmts = Seq.empty[WaccStmt]

  val mutConv = mutable.Map.empty[String, List[String]]
  mutConv.addAll(conversionMap)

  val mutVarTypes = mutable.Map.empty[String, Type]
  mutVarTypes.addAll(varTypes)

  for (stmt <- stmts) {
    val transformed =
      transformStatement(stmt, mutVarTypes, mutConv)
    transformedStmts = transformedStmts ++ transformed
  }

  transformedStmts
}

private def transformStatement(
    stmt: WaccStmt,
    varTypes: mutable.Map[String, Type],
    conversionMap: mutable.Map[String, List[String]]
): Seq[WaccStmt] = {
  stmt match {
    case WDeclare(t, WVar(id), expr) =>
      val ty = varTypes.getOrElse(
        id,
        getExpressionType(expr, conversionMap.toMap, varTypes.toMap, t)
      )
      Seq(
        WDeclare(
          ty,
          WVar(id),
          transformExpression(expr, varTypes.toMap, conversionMap.toMap, ty)
        )
      )

    case WAsgn(WVar(id), expr) =>
      val transformedExpr =
        transformExpression(expr, varTypes.toMap, conversionMap.toMap, TNone)
      var expectedType = varTypes.getOrElse(id, TNone)
      val actualType =
        getExpressionType(
          transformedExpr,
          conversionMap.toMap,
          varTypes.toMap,
          expectedType
        )

      val transformedSrc =
        transformExpression(
          WVar(id),
          varTypes.toMap,
          conversionMap.toMap,
          actualType
        )
      expectedType = getExpressionType(
        transformedSrc,
        conversionMap.toMap,
        varTypes.toMap,
        expectedType
      )

      val cid = transformedSrc match {
        case WVar(id) => id
        case _        => id
      }

      if (
        expectedType.isSome && actualType.isSome && expectedType != actualType
      ) {
        // Create new name
        val newVarName = s"${id}_conv_${conversionMap.size}"
        conversionMap.put(
          id,
          newVarName :: conversionMap.getOrElse(id, List.empty)
        )
        varTypes.put(newVarName, actualType)
        // Add declaration for the converted variable
        val declaration = WDeclare(
          actualType,
          WVar(newVarName),
          transformedExpr
        )
        Seq(declaration)
      } else {
        Seq(WAsgn(WVar(cid), transformedExpr))
      }

    case WAsgn(lhs, expr) =>
      Seq(
        WAsgn(
          transformLhs(lhs, varTypes.toMap, conversionMap.toMap, TNone),
          transformExpression(expr, varTypes.toMap, conversionMap.toMap, TNone)
        )
      )

    case WRead(t, id) =>
      Seq(
        WRead(
          t,
          transformExpression(id, varTypes.toMap, conversionMap.toMap, t)
        )
      )

    case WPrint(t, expr) =>
      Seq(
        WPrint(
          t,
          transformExpression(expr, varTypes.toMap, conversionMap.toMap, t)
        )
      )

    case WPrintln(t, expr) =>
      Seq(
        WPrintln(
          t,
          transformExpression(expr, varTypes.toMap, conversionMap.toMap, t)
        )
      )

    case WReturn(expr) =>
      Seq(
        WReturn(
          transformExpression(expr, varTypes.toMap, conversionMap.toMap, TNone)
        )
      )

    case WExit(expr) =>
      Seq(
        WExit(
          transformExpression(expr, varTypes.toMap, conversionMap.toMap, TInt)
        )
      )

    case WIfElse(cond, ifBlock, elseBlock) =>
      val transformedCond =
        transformExpression(cond, varTypes.toMap, conversionMap.toMap, TNone)
      // Convert condition appropriately
      val finalCond =
        transformExpression(
          transformedCond,
          varTypes.toMap,
          conversionMap.toMap,
          TBool
        )

      val transformedIfBlock = ifBlock.flatMap(s =>
        transformStatement(
          s,
          varTypes.clone(),
          conversionMap.clone()
        )
      )
      val transformedElseBlock = elseBlock.flatMap(s =>
        transformStatement(
          s,
          varTypes.clone(),
          conversionMap.clone()
        )
      )

      Seq(WIfElse(finalCond, transformedIfBlock, transformedElseBlock))

    case WWhile(cond, body) =>
      val transformedCond =
        transformExpression(cond, varTypes.toMap, conversionMap.toMap, TNone)
      // Convert condition appropriately
      val finalCond =
        transformExpression(
          transformedCond,
          varTypes.toMap,
          conversionMap.toMap,
          TBool
        )

      val transformedBody = body.flatMap(s =>
        transformStatement(
          s,
          varTypes.clone(),
          conversionMap.clone()
        )
      )

      Seq(WWhile(finalCond, transformedBody))

    case WBegin(bodyStmts) =>
      val transformedBody = bodyStmts.flatMap(s =>
        transformStatement(
          s,
          varTypes.clone(),
          conversionMap.clone()
        )
      )

      Seq(WBegin(transformedBody))

    case WFree(expr) =>
      Seq(
        WFree(
          transformExpression(expr, varTypes.toMap, conversionMap.toMap, TNone)
        )
      )

    case other =>
      Seq(other)
  }
}

private def transformExpression(
    expr: WaccExpr,
    varTypes: Map[String, Type],
    conversionMap: Map[String, List[String]],
    expectedType: Type
): WaccExpr = {
  // First transform the expression recursively
  val transformedExpr = expr match {
    // Convert variables if they have a mapping
    case WVar(id) if conversionMap.contains(id) =>
      getVar(id, conversionMap, varTypes, expectedType)

    // Handle complex expressions
    case WAdd(lhs, rhs) =>
      WAdd(
        transformExpression(lhs, varTypes, conversionMap, TInt),
        transformExpression(rhs, varTypes, conversionMap, TInt)
      )
    case WSub(lhs, rhs) =>
      WSub(
        transformExpression(lhs, varTypes, conversionMap, TInt),
        transformExpression(rhs, varTypes, conversionMap, TInt)
      )
    case WMul(lhs, rhs) =>
      WMul(
        transformExpression(lhs, varTypes, conversionMap, TInt),
        transformExpression(rhs, varTypes, conversionMap, TInt)
      )
    case WDiv(lhs, rhs) =>
      WDiv(
        transformExpression(lhs, varTypes, conversionMap, TInt),
        transformExpression(rhs, varTypes, conversionMap, TInt)
      )
    case WMod(lhs, rhs) =>
      WMod(
        transformExpression(lhs, varTypes, conversionMap, TInt),
        transformExpression(rhs, varTypes, conversionMap, TInt)
      )
    case WNeg(e) =>
      WNeg(transformExpression(e, varTypes, conversionMap, TInt))

    case WEq(lhs, rhs) =>
      // Get type of lhs
      val lhsType = getExpressionType(lhs, conversionMap, varTypes)
      WEq(
        transformExpression(lhs, varTypes, conversionMap, lhsType),
        transformExpression(rhs, varTypes, conversionMap, lhsType)
      )
    case WNeq(lhs, rhs) =>
      val lhsType = getExpressionType(lhs, conversionMap, varTypes)
      WNeq(
        transformExpression(lhs, varTypes, conversionMap, lhsType),
        transformExpression(rhs, varTypes, conversionMap, lhsType)
      )
    case WLt(lhs, rhs) =>
      WLt(
        transformExpression(lhs, varTypes, conversionMap, TInt),
        transformExpression(rhs, varTypes, conversionMap, TInt)
      )
    case WLte(lhs, rhs) =>
      WLte(
        transformExpression(lhs, varTypes, conversionMap, TInt),
        transformExpression(rhs, varTypes, conversionMap, TInt)
      )
    case WGt(lhs, rhs) =>
      WGt(
        transformExpression(lhs, varTypes, conversionMap, TInt),
        transformExpression(rhs, varTypes, conversionMap, TInt)
      )
    case WGte(lhs, rhs) =>
      WGte(
        transformExpression(lhs, varTypes, conversionMap, TInt),
        transformExpression(rhs, varTypes, conversionMap, TInt)
      )
    case WAnd(lhs, rhs) =>
      WAnd(
        transformExpression(lhs, varTypes, conversionMap, TBool),
        transformExpression(rhs, varTypes, conversionMap, TBool)
      )
    case WOr(lhs, rhs) =>
      WOr(
        transformExpression(lhs, varTypes, conversionMap, TBool),
        transformExpression(rhs, varTypes, conversionMap, TBool)
      )
    case WNot(e) =>
      WNot(transformExpression(e, varTypes, conversionMap, TBool))

    case WLen(e) =>
      WLen(transformExpression(e, varTypes, conversionMap, TArray(TNone)))
    case WOrd(e) =>
      WOrd(transformExpression(e, varTypes, conversionMap, TChar))
    case WChr(e) =>
      WChr(transformExpression(e, varTypes, conversionMap, TInt))

    case WArray(elems) =>
      WArray(
        elems.map(e => transformExpression(e, varTypes, conversionMap, TNone))
      )
    case WArrAccess(arr, index) =>
      WArrAccess(
        transformExpression(arr, varTypes, conversionMap, TNone),
        transformExpression(index, varTypes, conversionMap, TInt)
      )
    case WPair(fst, snd) =>
      WPair(
        transformExpression(fst, varTypes, conversionMap, TNone),
        transformExpression(snd, varTypes, conversionMap, TNone)
      )
    case WPairAccess(pair, isFirst) =>
      WPairAccess(
        transformExpression(pair, varTypes, conversionMap, TNone),
        isFirst
      )

    case WCall(name, args) =>
      WCall(
        name,
        args.map(a => transformExpression(a, varTypes, conversionMap, TNone))
      )

    case other => other
  }

  // Apply type conversion if needed
  val actualType =
    getExpressionType(transformedExpr, conversionMap, varTypes, expectedType)
  if (actualType != TNone && actualType != expectedType) {
    return convertValue(transformedExpr, actualType, expectedType)
  }

  transformedExpr
}

private def transformLhs(
    lhs: WaccExpr,
    varTypes: Map[String, Type],
    conversionMap: Map[String, List[String]],
    expectedType: Type
): WaccExpr = lhs match {
  case WVar(id) if conversionMap.contains(id) =>
    getVar(id, conversionMap, varTypes, expectedType)
  case WArrAccess(arr, index) =>
    WArrAccess(
      transformExpression(arr, varTypes, conversionMap, TNone),
      transformExpression(index, varTypes, conversionMap, TNone)
    )
  case WPairAccess(pair, isFirst) =>
    WPairAccess(
      transformExpression(pair, varTypes, conversionMap, TNone),
      isFirst
    )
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
  case (TMalleable, _) =>
    toType match {
      case TBool       => WBool(false)
      case TInt        => WInt(0)
      case TChar       => WChar(0)
      case TString     => WString("")
      case TArray(_)   => WArray(Seq.empty)
      case TPair(_, _) => WNull()
      case _           => WEmpty()
    }
  // Int conversions
  case (TInt, TBool) =>
    expr match {
      case WInt(0) => WBool(false)
      case WInt(_) => WBool(true)
      case _       => WNeq(expr, WInt(0))
    }
  case (TInt, TChar) => WChr(expr)
  case (TChar, TInt) => WOrd(expr)

  // Char and String
  case (TChar, TString) =>
    expr match {
      case WChar(c) => WString(c.toString)
      case _        => WString("")
    }
  case (_, TString) =>
    WString("")

  case _ => expr
}

def getExpressionType(
    expr: WaccExpr,
    conversionMap: Map[String, List[String]],
    varTypes: Map[String, Type],
    preferred: Type = TNone
): Type =
  expr match {
    case WEmpty()   => TMalleable
    case WInt(_)    => TInt
    case WChar(_)   => TChar
    case WBool(_)   => TBool
    case WString(_) => TString
    case WVar(id) =>
      if (conversionMap.contains(id)) {
        varTypes.getOrElse(
          conversionMap(id)
            .find(varTypes(_) == preferred)
            .getOrElse(conversionMap(id).head),
          TNone
        )
      } else {
        varTypes.getOrElse(id, TNone)
      }
    case WNull() => TPair(TNone, TNone)

    case WPair(fst, snd) =>
      TPair(
        getExpressionType(fst, conversionMap, varTypes),
        getExpressionType(snd, conversionMap, varTypes)
      )
    case WArray(elems) =>
      TArray(
        elems
          .map(e => getExpressionType(e, conversionMap, varTypes))
          .headOption
          .getOrElse(TNone)
      )
    case WArrAccess(arr, _) =>
      getExpressionType(arr, conversionMap, varTypes) match {
        case TArray(elemType) => elemType
        case _                => TNone
      }
    case WPairAccess(pair, true) =>
      getExpressionType(pair, conversionMap, varTypes) match {
        case TPair(fst, _) => fst
        case _             => TNone
      }
    case WPairAccess(pair, false) =>
      getExpressionType(pair, conversionMap, varTypes) match {
        case TPair(_, snd) => snd
        case _             => TNone
      }

    case WAdd(lhs, rhs) => TInt
    case WSub(lhs, rhs) => TInt
    case WMul(lhs, rhs) => TInt
    case WDiv(lhs, rhs) => TInt
    case WMod(lhs, rhs) => TInt
    case WNeg(expr)     => TInt

    case WEq(lhs, rhs)  => TBool
    case WNeq(lhs, rhs) => TBool
    case WLt(lhs, rhs)  => TBool
    case WLte(lhs, rhs) => TBool
    case WGt(lhs, rhs)  => TBool
    case WGte(lhs, rhs) => TBool
    case WAnd(lhs, rhs) => TBool
    case WOr(lhs, rhs)  => TBool
    case WNot(expr)     => TBool

    case WLen(expr)  => TInt
    case WOrd(expr)  => TInt
    case WChr(expr)  => TChar
    case WCall(_, _) => TNone
  }

def getVar(
    id: String,
    conversionMap: Map[String, List[String]],
    varTypes: Map[String, Type],
    t: Type
): WaccExpr = {
  if (conversionMap.contains(id)) {
    WVar(conversionMap(id).find(varTypes(_) == t || t == TNone).getOrElse(id))
  } else {
    WVar(id)
  }
}
