package wacc.decompiler.backend.aet

object DeOpt {
  import AET._

  def optAsgn(instrs: Seq[AETInstr]): Seq[AETInstr] = {
    val (usedVars, lastUsagePts) = analyzeVarUsage(instrs)
    removeRedundant(instrs, usedVars, lastUsagePts)
  }

  def analyzeVarUsage(
      instrs: Seq[AETInstr]
  ): (Set[String], Map[String, Int]) = {
    var usedVars = Set[String]()
    var lastUsage = Map[String, Int]()

    for ((instr, idx) <- instrs.zipWithIndex) {
      val varsUsed = getVarsUsed(instr)
      usedVars ++= varsUsed
      for (v <- varsUsed) {
        lastUsage += (v -> idx)
      }

      instr match {
        case IfElse(_, ifBlock, elseBlock) =>
          val (ifUsed, ifLastUsage) = analyzeVarUsage(ifBlock)
          val (elseUsed, elseLastUsage) = analyzeVarUsage(elseBlock)
          usedVars ++= ifUsed ++ elseUsed
          for (v <- ifUsed ++ elseUsed) {
            lastUsage += (v -> idx)
          }

        case While(_, body) =>
          val (bodyUsed, bodyLastUsage) = analyzeVarUsage(body)
          usedVars ++= bodyUsed
          for (v <- bodyUsed) {
            lastUsage += (v -> idx)
          }

        case _ =>
      }
    }

    (usedVars, lastUsage)
  }

  def getVarsUsed(instr: AETInstr): Set[String] = instr match {
    case Asgn(_, expr)      => findUsedVars(expr)
    case IfElse(cond, _, _) => findUsedVars(cond)
    case While(cond, _)     => findUsedVars(cond)
    case Call(_, args)      => args.flatMap(findUsedVars).toSet
    case Read(_)            => Set()
    case Print(expr)        => findUsedVars(expr)
    case Println()          => Set()
    case Exit(expr)         => findUsedVars(expr)
  }

  def removeRedundant(
      instrs: Seq[AETInstr],
      usedVars: Set[String],
      lastUsagePts: Map[String, Int]
  ): Seq[AETInstr] = {
    var result = Seq[AETInstr]()
    var lastAsgns = Map[String, (Int, AETInstr)]()

    for ((instr, idx) <- instrs.zipWithIndex) {
      instr match {
        case asgn @ Asgn(Var(id), expr) =>
          if (!usedVars.contains(id)) {} else if (
            expr match {
              case Var(exprId) if id == exprId => true
              case _                           => false
            }
          ) {} else if (lastAsgns.contains(id)) {
            val (prevIdx, prevInstr) = lastAsgns(id)
            result = result.filterNot(_ == prevInstr)
            lastAsgns += (id -> (idx, asgn))
            result = result :+ asgn
          } else {
            lastAsgns += (id -> (idx, asgn))
            result = result :+ asgn
          }

        case IfElse(cond, ifBlock, elseBlock) =>
          val varsInCond = findUsedVars(cond)
          for (v <- varsInCond) {
            lastAsgns -= v
          }
          val newIfBlock = removeRedundant(ifBlock, usedVars, lastUsagePts)
          val newElseBlock = removeRedundant(elseBlock, usedVars, lastUsagePts)
          lastAsgns = Map()
          result = result :+ IfElse(cond, newIfBlock, newElseBlock)

        case While(cond, body) =>
          val varsInCond = findUsedVars(cond)
          for (v <- varsInCond) {
            lastAsgns -= v
          }
          val newBody = removeRedundant(body, usedVars, lastUsagePts)
          lastAsgns = Map()
          result = result :+ While(cond, newBody)

        case otherInstr =>
          val usedInInstr = getVarsUsed(otherInstr)
          for (v <- usedInInstr) {
            lastAsgns -= v
          }
          result = result :+ otherInstr
      }
    }

    result
  }

  def findUsedVars(expr: AETExpr): Set[String] = expr match {
    case Var(id)          => Set(id)
    case b: BinaryAETExpr => findUsedVars(b.lhs) ++ findUsedVars(b.rhs)
    case u: UnaryAETExpr  => findUsedVars(u.expr)
    case _                => Set()
  }
}
