package wacc.decompiler.backend.map

import Wacc._
import Type._
import scala.collection.mutable

private abstract class Constraint {
  def resolve(t: Type, varTypes: Map[String, Type]): Type
}

private case class Is(e: WaccExpr, ts: (Map[String, Type] => Type)*)
    extends Constraint {
  override def resolve(t: Type, varTypes: Map[String, Type]): Type =
    ts.find(x => (t <*> x(varTypes)).isSome).getOrElse(_ => TNone)(varTypes)
}

private def isType(e: WaccExpr, t: Type*) =
  Is(e, t.map { x => (_: Map[String, Type]) => x }*)

private case class SameType(lhs: WaccExpr, rhs: WaccExpr) extends Constraint {
  override def resolve(t: Type, varTypes: Map[String, Type]): Type = {
    val leftType = getExpressionType(lhs, varTypes)
    val rightType = getExpressionType(rhs, varTypes)
    if (leftType != TNone && rightType == TNone) {
      leftType
    } else if (rightType != TNone && leftType == TNone) {
      rightType
    } else if (
      leftType != TNone && rightType != TNone && leftType == rightType
    ) {
      leftType
    } else {
      TNone
    }
  }
}

def typed(
    stmts: Seq[WaccStmt],
    assumed: Map[String, Type]
): (Type, Seq[WaccStmt]) = {
  val builder = mutable.ListBuffer[Constraint]()
  stmts.foreach(collect(_, builder))

  resolveConstraints(stmts, builder.result(), assumed)
}

private def collect(
    stmt: WaccStmt,
    builder: mutable.ListBuffer[Constraint]
): Unit = stmt match {
  case WDeclare(t, WVar(id), expr) =>
    builder.addOne(isType(expr, t))
    builder.addOne(isType(WVar(id), t))

  case WAsgn(id @ WVar(_), expr) =>
    builder.addOne(SameType(id, expr))
    builder.addOne(Is(id, inferExprType(expr, builder)))

  case WAsgn(WArrAccess(arr, index), expr) =>
    builder.addOne(isType(index, TInt))
    val elemType = inferExprType(expr, builder)
    builder.addOne(Is(expr, elemType))
    builder.addOne(Is(arr, x => TArray(elemType(x))))

  case WAsgn(WPairAccess(pair, true), expr) =>
    builder.addOne(
      Is(pair, x => TPair(inferExprType(expr, builder)(x), TNone))
    )

  case WAsgn(WPairAccess(pair, false), expr) =>
    builder.addOne(
      Is(pair, x => TPair(TNone, inferExprType(expr, builder)(x)))
    )

  case WRead(t, id, _) =>
    builder.addOne(isType(id, t))

  case WPrint(t, expr) =>
    builder.addOne(isType(expr, t))

  case WPrintln(t, expr) =>
    builder.addOne(isType(expr, t))

  case WReturn(expr) =>
  // TODO: Check if this is correct

  case WExit(expr) =>
    builder.addOne(isType(expr, TInt))

  case WIfElse(cond, ifBlock, elseBlock) =>
    builder.addOne(isType(cond, TBool))
    ifBlock.foreach(collect(_, builder))
    elseBlock.foreach(collect(_, builder))

  case WWhile(cond, body) =>
    builder.addOne(isType(cond, TBool))
    body.foreach(collect(_, builder))

  case WBegin(stmts) =>
    stmts.foreach(collect(_, builder))

  case WFree(expr) =>
    builder.addOne(isType(expr, TPair(TNone, TNone), TArray(TNone)))

  case _ =>
}

private def inferExprType(
    expr: WaccExpr,
    builder: mutable.ListBuffer[Constraint]
): Map[String, Type] => Type = expr match {
  case WEmpty()   => _ => TMalleable
  case WInt(_)    => _ => TInt
  case WChar(_)   => _ => TChar
  case WBool(_)   => _ => TBool
  case WString(_) => _ => TString
  case WVar(id)   => _.getOrElse(id, TNone)
  case WNull()    => _ => TPair(TNone, TNone)

  case WPair(fst, snd) =>
    x =>
      TPair(
        inferExprType(fst, builder)(x),
        inferExprType(snd, builder)(x)
      )
  case WArray(elems) =>
    x =>
      TArray(
        elems.map(inferExprType(_, builder)(x)).headOption.getOrElse(TNone)
      )
  case WArrAccess(arr, _) =>
    x =>
      val arrayType = inferExprType(arr, builder)(x)
      arrayType match {
        case TArray(elemType) => elemType
        case _                => TNone
      }
  case WPairAccess(pair, true) =>
    x =>
      val pairType = inferExprType(pair, builder)(x)
      pairType match {
        case TPair(fst, _) => fst
        case _             => TNone
      }
  case WPairAccess(pair, false) =>
    x =>
      val pairType = inferExprType(pair, builder)(x)
      pairType match {
        case TPair(_, snd) => snd
        case _             => TNone
      }

  // Arithmetic operations
  case WAdd(lhs, rhs) =>
    builder.addOne(isType(lhs, TInt))
    builder.addOne(isType(rhs, TInt))
    _ => TInt
  case WSub(lhs, rhs) =>
    builder.addOne(isType(lhs, TInt))
    builder.addOne(isType(rhs, TInt))
    _ => TInt
  case WMul(lhs, rhs) =>
    builder.addOne(isType(lhs, TInt))
    builder.addOne(isType(rhs, TInt))
    _ => TInt
  case WDiv(lhs, rhs) =>
    builder.addOne(isType(lhs, TInt))
    builder.addOne(isType(rhs, TInt))
    _ => TInt
  case WMod(lhs, rhs) =>
    builder.addOne(isType(lhs, TInt))
    builder.addOne(isType(rhs, TInt))
    _ => TInt
  case WNeg(expr) =>
    builder.addOne(isType(expr, TInt))
    _ => TInt

  // Comparison operations
  case WEq(lhs, rhs) =>
    builder.addOne(Is(rhs, inferExprType(lhs, builder)))
    builder.addOne(Is(lhs, inferExprType(rhs, builder)))
    _ => TBool
  case WNeq(lhs, rhs) =>
    builder.addOne(Is(rhs, inferExprType(lhs, builder)))
    builder.addOne(Is(lhs, inferExprType(rhs, builder)))
    _ => TBool
  case WLt(lhs, rhs) =>
    builder.addOne(isType(lhs, TInt))
    builder.addOne(isType(rhs, TInt))
    _ => TBool
  case WLte(lhs, rhs) =>
    builder.addOne(isType(lhs, TInt))
    builder.addOne(isType(rhs, TInt))
    _ => TBool
  case WGt(lhs, rhs) =>
    builder.addOne(isType(lhs, TInt))
    builder.addOne(isType(rhs, TInt))
    _ => TBool
  case WGte(lhs, rhs) =>
    builder.addOne(isType(lhs, TInt))
    builder.addOne(isType(rhs, TInt))
    _ => TBool
  case WAnd(lhs, rhs) =>
    builder.addOne(isType(lhs, TBool))
    builder.addOne(isType(rhs, TBool))
    _ => TBool
  case WOr(lhs, rhs) =>
    builder.addOne(isType(lhs, TBool))
    builder.addOne(isType(rhs, TBool))
    _ => TBool
  case WNot(expr) =>
    builder.addOne(isType(expr, TBool))
    _ => TBool

  case WLen(expr) =>
    builder.addOne(isType(expr, TArray(TNone)))
    _ => TInt
  case WOrd(expr) =>
    builder.addOne(isType(expr, TChar))
    _ => TInt
  case WChr(expr) =>
    builder.addOne(isType(expr, TInt))
    _ => TChar
  case WCall(_, _) => _ => TNone // TODO: Infer type from assumed
}

private def resolveConstraints(
    stmts: Seq[WaccStmt],
    constraints: Seq[Constraint],
    typeMap: Map[String, Type]
): (Type, Seq[WaccStmt]) = {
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
  var arrayElemTypes = Map.empty[String, Type]

  // First, collect array element types
  for (constraint <- constraints) {
    constraint match {
      case Is(WArrAccess(WVar(id), _), _*) =>
        val expectedType = constraint.resolve(TNone, varTypes)
        if (expectedType.isSome)
          arrayElemTypes = arrayElemTypes + (id -> expectedType)
      case _ =>
    }
  }

  // Now iterate over all constraints until the type map stabilizes.
  var changed = true
  var iterations = 0
  val maxIterations = 10

  while (changed && iterations < maxIterations) {
    changed = false
    iterations += 1
    // Inside your fixed point loop:
    for (constraint <- constraints) {
      constraint match {
        case Is(WVar(id), _*) =>
          val expectedType = constraint.resolve(TNone, varTypes)
          if (
            (expectedType.isSome) && varTypes.getOrElse(
              id,
              TNone
            ) != expectedType
          ) {
            varTypes = varTypes + (id -> expectedType)
            changed = true
          }
        case SameType(WVar(x), WVar(y)) =>
          (varTypes.get(x), varTypes.get(y)) match {
            case (Some(tx), Some(ty)) if (!tx.isSome) && (ty.isSome) =>
              varTypes = varTypes + (x -> ty)
              changed = true
            case (Some(tx), Some(ty)) if (tx.isSome) && (!ty.isSome) =>
              varTypes = varTypes + (y -> tx)
              changed = true
            case (None, Some(ty)) if (ty.isSome) =>
              varTypes = varTypes + (x -> ty)
              changed = true
            case (Some(tx), None) if (tx.isSome) =>
              varTypes = varTypes + (y -> tx)
              changed = true
            case _ =>
          }

        case SameType(WVar(id), expr) =>
          val resolved = constraint.resolve(TNone, varTypes)
          if ((resolved.isSome) && !(varTypes.getOrElse(id, TNone)).isSome) {
            varTypes = varTypes + (id -> resolved)
            changed = true
          }
        case SameType(expr, WVar(id)) =>
          val resolved = constraint.resolve(TNone, varTypes)
          if ((resolved.isSome) && !(varTypes.getOrElse(id, TNone)).isSome) {
            varTypes = varTypes + (id -> resolved)
            changed = true
          }
        // Handle Is constraints as before...
        case _ =>
      }
    }
  }

  // After the fixed point, update any arrays with their collected element types.
  val finalVarTypes = varTypes.map {
    case (id, TArray(TNone)) if arrayElemTypes.contains(id) =>
      (id, TArray(arrayElemTypes(id)))
    case other => other
  }

  finalVarTypes
}

private def transformStatements(
    stmts: Seq[WaccStmt],
    varTypes: Map[String, Type],
    conversionMap: Map[String, List[String]]
): (Type, Seq[WaccStmt]) = {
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

  // Third pass: Remove all Malleable types
  val f = resolveMalleables(transformedStmts, mutVarTypes)

  // Last pass: Find return type by looking through returns
  val returnType = f
    .collectFirst { case WReturn(expr) =>
      getExpressionType(expr, mutVarTypes.toMap)
    }
    .getOrElse(TNone)

  (returnType, f)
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
        getExpressionType(expr, varTypes.toMap, t)
      )
      Seq(
        WDeclare(
          ty,
          WVar(id),
          transformExpression(expr, varTypes.toMap, conversionMap.toMap, ty)
        )
      )

    case WAsgn(WVar(id), expr) =>
      var expectedType = varTypes.getOrElse(
        conversionMap.getOrElse(id, Seq(id)).headOption.getOrElse(id),
        TNone
      )
      val transformedExpr =
        transformExpression(
          expr,
          varTypes.toMap,
          conversionMap.toMap,
          expectedType
        )
      val actualType =
        getExpressionType(
          transformedExpr,
          varTypes.toMap,
          expectedType
        )

      val transformedSrc =
        getVar(id, conversionMap.toMap, varTypes.toMap, actualType)
      expectedType = getExpressionType(
        transformedSrc,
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
        val newVarName =
          s"${id}_conv_${conversionMap.getOrElse(id, List.empty).size}"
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

    case WRead(t, WVar(id), e) =>
      val newId = s"${id}_conv_${conversionMap.getOrElse(id, List.empty).size}"
      conversionMap.put(
        id,
        newId :: conversionMap.getOrElse(id, List.empty)
      )
      varTypes.put(newId, t)

      Seq(
        WDeclare(
          t,
          WVar(newId),
          transformExpression(e, varTypes.toMap, conversionMap.toMap, t)
        ),
        WRead(
          t,
          WVar(newId),
          WEmpty()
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
        transformExpression(cond, varTypes.toMap, conversionMap.toMap, TBool)

      val cmap1 = conversionMap.clone()
      val cmap2 = conversionMap.clone()

      var transformedIfBlock = ifBlock.flatMap(s =>
        transformStatement(
          s,
          varTypes,
          cmap1
        )
      )
      var transformedElseBlock = elseBlock.flatMap(s =>
        transformStatement(
          s,
          varTypes,
          cmap2
        )
      )

      val cmap = cmap1 ++ cmap2

      if (transformedIfBlock.isEmpty) {
        transformedIfBlock = Seq(WSkip())
      }

      if (transformedElseBlock.isEmpty) {
        transformedElseBlock = Seq(WSkip())
      }

      // 1. Detect if both branches have a declare of the same type with the same id
      val ifDeclares = transformedIfBlock.collect {
        case d @ WDeclare(_, WVar(_), _) => d
      }

      val elseDeclares = transformedElseBlock.collect {
        case d @ WDeclare(_, WVar(_), _) => d
      }

      // Find matching declarations in both branches
      val matchingDeclares = ifDeclares.flatMap { ifDeclare =>
        elseDeclares
          .find(elseDeclare =>
            ifDeclare.id == elseDeclare.id && ifDeclare.t == elseDeclare.t
          )
          .map(elseDeclare => (ifDeclare, elseDeclare))
      }

      if (matchingDeclares.nonEmpty) {
        // 2. Replace declares with assigns and create root declares
        val rootDeclares = matchingDeclares.map {
          case (ifDeclare, elseDeclare) =>
            val id = ifDeclare.id match {
              case WVar(id) => id
              case _        => ""
            }
            val originalId = id.split("_").head
            conversionMap.put(
              originalId,
              id :: cmap.getOrElse(originalId, List.empty)
            )
            varTypes.put(id, ifDeclare.t)
            WDeclare(
              ifDeclare.t,
              ifDeclare.id,
              convertValue(WEmpty(), TMalleable, ifDeclare.t)
            )
        }

        // Replace declares with assigns in if block
        val updatedIfBlock = transformedIfBlock.flatMap {
          case declare: WDeclare
              if matchingDeclares.exists(_._1.id == declare.id) =>
            val value = declare.expr
            Seq(WAsgn(declare.id, value))
          case other => Seq(other)
        }

        // Replace declares with assigns in else block
        val updatedElseBlock = transformedElseBlock.flatMap {
          case declare: WDeclare
              if matchingDeclares.exists(_._2.id == declare.id) =>
            val value = declare.expr
            Seq(WAsgn(declare.id, value))
          case other => Seq(other)
        }

        // Return the root declares followed by the if-else with updated blocks
        rootDeclares ++ Seq(
          WIfElse(transformedCond, updatedIfBlock, updatedElseBlock)
        )
      } else {
        // No matching declares, return the original if-else
        Seq(WIfElse(transformedCond, transformedIfBlock, transformedElseBlock))
      }

    case WWhile(cond, body) =>
      val transformedCond =
        transformExpression(cond, varTypes.toMap, conversionMap.toMap, TBool)

      val cmap = conversionMap.clone()

      val transformedBody = body.flatMap(s =>
        transformStatement(
          s,
          varTypes,
          cmap
        )
      )

      if (transformedBody.isEmpty) {
        Seq(WSkip())
      } else {
        Seq(WWhile(transformedCond, transformedBody))
      }

    case WBegin(bodyStmts) =>
      var transformedBody = bodyStmts.flatMap(s =>
        transformStatement(
          s,
          varTypes,
          conversionMap.clone()
        )
      )

      if (transformedBody.isEmpty) {
        transformedBody = Seq(WSkip())
      }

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

  def transformBinOpS(e: WaccBinOp, cons: (WaccExpr, WaccExpr) => WaccBinOp) =
    val lhsType = getExpressionType(e.lhs, varTypes)
    val rhsType = getExpressionType(e.rhs, varTypes)

    val rhsTypeAtt = getExpressionType(
      transformExpression(e.lhs, varTypes, conversionMap, rhsType),
      varTypes,
      rhsType
    )

    if (rhsType != rhsTypeAtt) {
      cons(
        transformExpression(e.lhs, varTypes, conversionMap, lhsType),
        transformExpression(e.rhs, varTypes, conversionMap, lhsType)
      )
    } else {
      cons(
        transformExpression(e.lhs, varTypes, conversionMap, rhsType),
        transformExpression(e.rhs, varTypes, conversionMap, rhsType)
      )
    }

  def transformBinOp(e: WaccBinOp, cons: (WaccExpr, WaccExpr) => WaccBinOp) =
    cons(
      transformExpression(e.lhs, varTypes, conversionMap, e.innerType),
      transformExpression(e.rhs, varTypes, conversionMap, e.innerType)
    )

  def transformUnOp(e: WaccUnOp, cons: WaccExpr => WaccUnOp) =
    cons(transformExpression(e.expr, varTypes, conversionMap, e.innerType))

  val transformedExpr = expr match {
    // Convert variables if they have a mapping
    case WVar(id) if conversionMap.contains(id) =>
      getVar(id, conversionMap, varTypes, expectedType)

    case x: WAdd => transformBinOp(x, WAdd(_, _))
    case x: WSub => transformBinOp(x, WSub(_, _))
    case x: WMul => transformBinOp(x, WMul(_, _))
    case x: WDiv => transformBinOp(x, WDiv(_, _))
    case x: WMod => transformBinOp(x, WMod(_, _))

    case x: WEq  => transformBinOpS(x, WEq(_, _))
    case x: WNeq => transformBinOpS(x, WNeq(_, _))

    case x: WLt  => transformBinOp(x, WLt(_, _))
    case x: WLte => transformBinOp(x, WLte(_, _))
    case x: WGt  => transformBinOp(x, WGt(_, _))
    case x: WGte => transformBinOp(x, WGte(_, _))
    case x: WAnd => transformBinOp(x, WAnd(_, _))
    case x: WOr  => transformBinOp(x, WOr(_, _))

    case x: WNeg => transformUnOp(x, WNeg(_))
    case x: WNot => transformUnOp(x, WNot(_))
    case x: WLen => transformUnOp(x, WLen(_))
    case x: WOrd => transformUnOp(x, WOrd(_))
    case x: WChr => transformUnOp(x, WChr(_))

    case WArray(elems) =>
      WArray(
        elems.map(e => transformExpression(e, varTypes, conversionMap, TNone))
      )
    case WArrAccess(arr, index) =>
      val arrExprType = getExpressionType(arr, varTypes)
      val expectedArrType = arrExprType match {
        case TArray(elemType) => TArray(elemType)
        case _                => TArray(TNone)
      }

      WArrAccess(
        transformExpression(arr, varTypes, conversionMap, expectedArrType),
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
      def getArg(arg: (String, Type, WaccExpr)): (String, Type, WaccExpr) = {
        val t = getExpressionType(arg._3, varTypes)
        (arg._1, t, transformExpression(arg._3, varTypes, conversionMap, t))
      }
      WCall(
        name,
        args.map(getArg)
      )

    case other => other
  }

  // Apply type conversion if needed
  val actualType =
    getExpressionType(transformedExpr, varTypes, expectedType)
  if (
    actualType != TNone && actualType != expectedType && expectedType != TNone
  ) {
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
      transformExpression(arr, varTypes, conversionMap, TArray(TMalleable)),
      transformExpression(index, varTypes, conversionMap, TInt)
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
      case TChar       => WChar('0')
      case TString     => WString("")
      case TArray(_)   => WArray(Seq.empty)
      case TPair(_, _) => WNull()
      case _           => WEmpty()
    }
  case (_, TMalleable) => expr
  // Int conversions
  case (TInt, TBool) => WNeq(expr, WInt(0))
  case (TInt, TChar) => WChr(expr)
  case (TChar, TInt) => WOrd(expr)

  case _ => expr
}

def getExpressionType(
    expr: WaccExpr,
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
      varTypes.getOrElse(id, TNone)
    case WNull() => TPair(TNone, TNone)

    case WPair(fst, snd) =>
      TPair(
        getExpressionType(fst, varTypes),
        getExpressionType(snd, varTypes)
      )
    case WArray(elems) =>
      TArray(
        elems
          .map(e => getExpressionType(e, varTypes))
          .headOption
          .getOrElse(TNone)
      )
    case WArrAccess(arr, _) =>
      getExpressionType(arr, varTypes) match {
        case TArray(elemType) => elemType
        case _                => TNone
      }
    case WPairAccess(pair, true) =>
      getExpressionType(pair, varTypes) match {
        case TPair(fst, _) => fst
        case _             => TNone
      }
    case WPairAccess(pair, false) =>
      getExpressionType(pair, varTypes) match {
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
    WVar(conversionMap(id).headOption.getOrElse(id))
  } else {
    WVar(id)
  }
}

def resolveType(
    id: String,
    stmts: Seq[WaccStmt],
    varTypes: Map[String, Type]
): Type = stmts match {
  case WAsgn(WVar(`id`), expr) :: rest if expr != WEmpty() =>
    val t = getExpressionType(expr, varTypes)
    if (t == TNone)
      resolveType(id, rest, varTypes)
    else
      t
  case WAsgn(expr, WVar(`id`)) :: rest =>
    val t = getExpressionType(expr, varTypes)
    if (t == TNone)
      resolveType(id, rest, varTypes)
    else
      t
  case WIfElse(cond, ifBlock, elseBlock) :: rest =>
    val ifblock = resolveType(id, ifBlock, varTypes)
    if (ifblock != TNone) {
      ifblock
    } else {
      val elseblock = resolveType(id, elseBlock, varTypes)
      if (elseblock != TNone) {
        elseblock
      } else {
        resolveType(id, rest, varTypes)
      }
    }
  case WWhile(cond, stmts) :: rest =>
    val whileblock = resolveType(id, stmts, varTypes)
    if (whileblock != TNone) {
      whileblock
    } else {
      resolveType(id, rest, varTypes)
    }
  case WBegin(stmts) :: rest =>
    val beginblock = resolveType(id, stmts, varTypes)
    if (beginblock != TNone) {
      beginblock
    } else {
      resolveType(id, rest, varTypes)
    }
  case _ :: rest => resolveType(id, rest, varTypes)
  case Nil       => TNone
}
def resolveMalleables(
    stmts: Seq[WaccStmt],
    varTypes: mutable.Map[String, Type]
): Seq[WaccStmt] = {
  val deadVars = mutable.Set.empty[String]
  val declaredVars = mutable.Set.empty[String]
  val usedVars = mutable.Set.empty[String]

  // First pass: identify all declared variables
  def trackDeclaredVars(ss: Seq[WaccStmt]): Unit = ss.foreach {
    case WDeclare(_, WVar(id), _) => declaredVars.add(id)
    case WIfElse(_, ifBlock, elseBlock) =>
      trackDeclaredVars(ifBlock)
      trackDeclaredVars(elseBlock)
    case WWhile(_, body) => trackDeclaredVars(body)
    case WBegin(body)    => trackDeclaredVars(body)
    case _               => // Skip other statement types
  }

  // Second pass: identify all variable usages
  def trackUsedVars(ss: Seq[WaccStmt]): Unit = ss.foreach {
    case WDeclare(_, _, expr) => findUsedVarsInExpr(expr)
    case WAsgn(lhs, rhs) =>
      findUsedVarsInExpr(rhs)
      // For array access and similar cases in left-hand side
      lhs match {
        case WArrAccess(arr, idx) =>
          findUsedVarsInExpr(arr)
          findUsedVarsInExpr(idx)
        case WPairAccess(pair, _) => findUsedVarsInExpr(pair)
        case WVar(id)             => usedVars.add(id)
      }
    case WIfElse(cond, ifBlock, elseBlock) =>
      findUsedVarsInExpr(cond)
      trackUsedVars(ifBlock)
      trackUsedVars(elseBlock)
    case WWhile(cond, body) =>
      findUsedVarsInExpr(cond)
      trackUsedVars(body)
    case WBegin(body)      => trackUsedVars(body)
    case WPrint(_, expr)   => findUsedVarsInExpr(expr)
    case WPrintln(_, expr) => findUsedVarsInExpr(expr)
    case WRead(_, expr, _) => findUsedVarsInExpr(expr)
    case WReturn(expr)     => findUsedVarsInExpr(expr)
    case WExit(expr)       => findUsedVarsInExpr(expr)
    case WFree(expr)       => findUsedVarsInExpr(expr)
    case _                 => // Skip other statement types
  }

  def findUsedVarsInExpr(expr: WaccExpr): Unit = expr match {
    case WVar(id) => usedVars.add(id)
    case WPair(fst, snd) =>
      findUsedVarsInExpr(fst)
      findUsedVarsInExpr(snd)
    case WArray(elems) => elems.foreach(findUsedVarsInExpr)
    case WArrAccess(arr, idx) =>
      findUsedVarsInExpr(arr)
      findUsedVarsInExpr(idx)
    case WPairAccess(pair, _) => findUsedVarsInExpr(pair)
    case WAdd(lhs, rhs) =>
      findUsedVarsInExpr(lhs)
      findUsedVarsInExpr(rhs)
    case WSub(lhs, rhs) =>
      findUsedVarsInExpr(lhs)
      findUsedVarsInExpr(rhs)
    case WMul(lhs, rhs) =>
      findUsedVarsInExpr(lhs)
      findUsedVarsInExpr(rhs)
    case WDiv(lhs, rhs) =>
      findUsedVarsInExpr(lhs)
      findUsedVarsInExpr(rhs)
    case WMod(lhs, rhs) =>
      findUsedVarsInExpr(lhs)
      findUsedVarsInExpr(rhs)
    case WNeg(e) => findUsedVarsInExpr(e)
    case WEq(lhs, rhs) =>
      findUsedVarsInExpr(lhs)
      findUsedVarsInExpr(rhs)
    case WNeq(lhs, rhs) =>
      findUsedVarsInExpr(lhs)
      findUsedVarsInExpr(rhs)
    case WLt(lhs, rhs) =>
      findUsedVarsInExpr(lhs)
      findUsedVarsInExpr(rhs)
    case WLte(lhs, rhs) =>
      findUsedVarsInExpr(lhs)
      findUsedVarsInExpr(rhs)
    case WGt(lhs, rhs) =>
      findUsedVarsInExpr(lhs)
      findUsedVarsInExpr(rhs)
    case WGte(lhs, rhs) =>
      findUsedVarsInExpr(lhs)
      findUsedVarsInExpr(rhs)
    case WAnd(lhs, rhs) =>
      findUsedVarsInExpr(lhs)
      findUsedVarsInExpr(rhs)
    case WOr(lhs, rhs) =>
      findUsedVarsInExpr(lhs)
      findUsedVarsInExpr(rhs)
    case WNot(e)        => findUsedVarsInExpr(e)
    case WLen(e)        => findUsedVarsInExpr(e)
    case WOrd(e)        => findUsedVarsInExpr(e)
    case WChr(e)        => findUsedVarsInExpr(e)
    case WCall(_, args) => args.foreach(x => findUsedVarsInExpr(x._3))
    case _              => // Other expression types don't use variables
  }

  // Run the analysis
  trackDeclaredVars(stmts)
  trackUsedVars(stmts)

  // All declared variables that aren't used are dead
  declaredVars.foreach { id =>
    if (!usedVars.contains(id)) {
      deadVars.add(id)
    }
  }

  // Process statements, removing dead variable declarations
  val scanned = stmts.map {
    case WDeclare(TMalleable, WVar(id), WEmpty()) =>
      val t = resolveType(id, stmts, varTypes.toMap)
      if (t == TNone || t == TArray(TNone) || deadVars.contains(id)) {
        deadVars.add(id)
        WSkip()
      } else {
        varTypes.put(id, t)
        WDeclare(t, WVar(id), convertValue(WEmpty(), TMalleable, t))
      }
    case decl @ WDeclare(_, WVar(id), _) =>
      if (deadVars.contains(id)) {
        WSkip()
      } else {
        decl
      }
    case other => other
  }

  val vt = varTypes.toMap

  def filter(ss: Seq[WaccStmt]): Seq[WaccStmt] = ss
    .collect {
      case x @ WAsgn(WVar(id), _) if !deadVars.contains(id) => x
      case x @ WAsgn(_, WVar(id)) if !deadVars.contains(id) => x
      case x @ WAsgn(WArrAccess(_, _), _)                   => x
      case WIfElse(cond, ifBlock, elseBlock) =>
        WIfElse(
          cond,
          filter(ifBlock),
          filter(elseBlock)
        )
      case WWhile(cond, body) =>
        WWhile(
          cond,
          filter(body)
        )
      case WBegin(stmts) =>
        WBegin(
          filter(stmts)
        )
      case x: (WDeclare | WExit | WFree | WPrint | WPrintln | WRead | WReturn |
            WSkip) =>
        x
    }
    .filter {
      case WAsgn(WVar(i1), WVar(i2)) =>
        vt.getOrElse(i1, TNone) == vt.getOrElse(i2, TNone)
      case WAsgn(WVar(i1), WArrAccess(WVar(i2), e)) =>
        TArray(vt.getOrElse(i1, TNone)) == vt.getOrElse(i2, TNone)
      case _ => true
    }

  // Remove any stmts that contain a dead var
  filter(scanned)
}
