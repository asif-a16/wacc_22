package wacc.decompiler.backend.map

import wacc.decompiler.frontend._
import wacc.decompiler.backend.cfa._

import wacc.frontend.ast._
import wacc.frontend.ast.Expr.Expr
import wacc.frontend.ast.Stmt.Stmt
import wacc.frontend.ast.Type.TUnknown

class MappingCtx(val isMain: Boolean)

def demap(cfa: CFAFunction): Func[Raw] = {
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
      demapInstrs(instrs) ++ demapBlocks(rest)
    case Nil => Nil
    case CFAIfElse(cond, ifBlock, elseBlock) :: rest =>
      val condStmts = demapInstrs(cond.instrs)
      val ifStmts = demapBlocks(Seq(ifBlock))
      val elseStmts = demapBlocks(Seq(elseBlock))
      condStmts ++ ifStmts ++ elseStmts ++ demapBlocks(rest)
    case CFALoop(pre, cond, body) :: rest =>
      val preStmts = pre.flatMap {
        case CFAInstrs(instrs) => demapInstrs(instrs)
        case _ => Nil
      }.toList
      val condStmts = demapInstrs(cond.instrs)
      val bodyStmts = demapBlocks(body)
      preStmts ++ condStmts ++ bodyStmts ++ demapBlocks(rest)
  }

def demapInstrs(instrs: Seq[DeInstr])(using ctx: MappingCtx): List[Stmt[Raw]] =
  instrs match {
    case DeMov(DeReg(r), DeImm(x)) :: rest =>
      val variable: Ident = Ident(r)
      val value: Expr = Expr.IntLiteral(x)
      Stmt.Declare(Type.TInt(), variable, value) :: demapInstrs(rest)
    case DeRet(_) :: _ if !ctx.isMain =>
      val ident: Ident = Ident("rax")
      val ret: Expr = Expr.Identifier(ident)
      List(Stmt.Return(ret))
    case x :: rest   =>
      println(x)
      demapInstrs(rest)
    case Nil => Nil
  }
