package wacc.decompiler.backend.map

import wacc.decompiler.frontend._
import wacc.decompiler.backend.cfa._

import wacc.frontend.ast._
import wacc.frontend.ast.Expr.Expr
import wacc.frontend.ast.Stmt.Stmt
import wacc.frontend.ast.Type.TUnknown

import scala.collection.mutable

class MappingCtx(val isMain: Boolean) {
  val varLocations: mutable.Map[DeOperand, Int] = mutable.Map.empty

  def getOrCreateVar(op: DeOperand): Int =
    varLocations.getOrElseUpdate(op, varLocations.size)
}

def demap(cfa: CFAFunction): Func[Raw] = {
  println(cfa)
  given MappingCtx = MappingCtx(cfa.isMain)
  val stmts = demapBlocks(cfa.blocks)
  val ps: List[Param] = List.empty
  val i: Ident = Ident(cfa.name)
  val r: Raw = Raw(stmts)
  Func(TUnknown(), i, ps, r)
}

def demapBlocks(blocks: Seq[CFABlock])(using MappingCtx): List[Stmt[Raw]] =
  blocks match {
    case CFAInstrs(instrs) :: rest =>
      demapInstrs(instrs)._1 ++ demapBlocks(rest)
    case CFAIfElse(cond, ifBlock, elseBlock) :: rest =>
      println("ifelse")
      val (condStmts, dst) = demapInstrs(cond.instrs)
      condStmts ++ List(
        Stmt.If(
          Expr
            .Eq(Expr.Identifier(dst.get): Expr, Expr.IntLiteral(0): Expr): Expr,
          Raw(demapBlocks(Seq(ifBlock))): Raw,
          Raw(demapBlocks(Seq(elseBlock))): Raw
        ): Stmt[Raw]
      ) ++ demapBlocks(rest)
    case CFALoop(pre, cond, body) :: rest =>
      val preStmts = demapBlocks(pre)
      val (condStmts, dst) = demapInstrs(cond.instrs)
      preStmts ++ condStmts ++ List(
        Stmt.While(
          Expr
            .Eq(Expr.Identifier(dst.get): Expr, Expr.IntLiteral(0): Expr): Expr,
          Raw(demapBlocks(body)): Raw
        ): Stmt[Raw]
      ) ++ demapBlocks(rest)
    case _ => Nil
  }

def demapInstrs(
    instrs: Seq[DeInstr]
)(using ctx: MappingCtx): (List[Stmt[Raw]], Option[Ident]) =
  instrs match {
    case DeMov(dst, src) :: rest =>
      (
        demapInstrs(rest)._1 :+ Stmt.Asgn(demapOperand(dst), demapOperand(src)),
        Some(getVar(dst))
      )
    case DeRet(_) :: _ if !ctx.isMain =>
      val ident: Ident = Ident("rax")
      val ret: Expr = Expr.Identifier(ident)
      (List(Stmt.Return(ret)), None)
    case DeAdd(dst, src) :: rest =>
      val dest: Expr = demapOperand(dst)
      val source: Expr = Expr.Add(dest, demapOperand(src))
      (demapInstrs(rest)._1 :+ Stmt.Asgn(dest, source), Some(getVar(dst)))
    case DeSub(dst, src) :: rest =>
      val dest: Expr = demapOperand(dst)
      val source: Expr = Expr.Sub(dest, demapOperand(src))
      (demapInstrs(rest)._1 :+ Stmt.Asgn(dest, source), Some(getVar(dst)))
    case x :: rest =>
      println(x)
      demapInstrs(rest)
    case Nil => (Nil, None)
  }

def demapOperand(op: DeOperand)(using ctx: MappingCtx): Expr =
  op match {
    case DeImm(x) => Expr.IntLiteral(x)
    case x        => Expr.Identifier(Ident(s"r${ctx.getOrCreateVar(x)}"): Ident)
  }

def getVar(op: DeOperand)(using ctx: MappingCtx): Ident =
  Ident(s"r${ctx.getOrCreateVar(op)}")
