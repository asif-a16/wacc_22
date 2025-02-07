package wacc.frontend.symbol

import wacc.frontend.ast._
import wacc.error._
import wacc.error.RedefinitionError

import wacc.frontend.ast.Type._
import wacc.frontend.ast.Stmt._
import wacc.frontend.ast.Expr._

object symbol_table {
  def symbol(
      ctx: ErrorContext
  )(original: Errorable[ParseTree]): Errorable[AST] = {
    implicit val errorContext: ErrorContext = ctx
    val funcTable = collectFunctionDefinitions(original)
    val funcSymbolTables = processFunctionBodies(original, funcTable)
    val mainSymbolTable = createSymbolTable(
      original.t.stmts,
      (Map.empty[Ident, Symbol.Variable], funcTable),
      original.errors
    )
    Errorable(Program(funcSymbolTables, mainSymbolTable), original.errors)
  }

  private def collectFunctionDefinitions(
      original: Errorable[ParseTree]
  )(implicit ctx: ErrorContext): Map[Ident, Symbol.Function] = {
    original.t.funcs.foldLeft(Map.empty[Ident, Symbol.Function]) { (acc, f) =>
      if (acc.contains(f.ident)) {
        original.errors ++= RedefinitionError.basic(f.ident, acc.keySet.filter(_ == f.ident).toList(0), false)
        acc
      } else {
        acc + (f.ident -> Symbol.Function(f.t, f.params.map(_.t)))
      }
    }
  }

  private def processFunctionBodies(
      original: Errorable[ParseTree],
      funcTable: Map[Ident, Symbol.Function]
  )(implicit ctx: ErrorContext): List[Func[SymbolTabled]] = {
    original.t.funcs.map { f =>
      val scope = createSymbolTable(
        f.stmts,
        (
          f.params.foldLeft(Map.empty[Ident, Symbol.Variable]) { (acc, param) =>
            if (acc.contains(param.ident)) {
              original.errors ++= RedefinitionError.basic(param.ident, acc.keySet.filter(_ == param.ident).toList(0), true)
              acc
            } else {
              acc + (param.ident -> Symbol.Variable(param.t))
            }
          },
          funcTable
        ),
        original.errors,
        f.params.map(_.ident)
      )
      Func(f.t, f.ident, f.params, scope)(f.pos)
    }
  }

  def createSymbolTable(
      originalStatements: List[Stmt[Raw]],
      parentSymbolTable: SymbolTable,
      errors: Errors,
      params: List[Ident] = Nil
  )(implicit ctx: ErrorContext): SymbolTabled = {

    // @annotation.tailrec
    def process(
        stmts: List[Stmt[Raw]],
        currentSymbolTable: SymbolTable,
        scopedStmts: SymbolTabled
    ): SymbolTabled = stmts match {
      case Nil => SymbolTabled(Nil, currentSymbolTable)
      case stmt :: rest =>
        stmt match {
          case Stmt.Declare(t: Type, ident: Ident, _) =>
            if (currentSymbolTable._1.contains(ident)) {
              errors ++= RedefinitionError.basic(ident, currentSymbolTable._1.keySet.filter(_ == ident).toList(0), true)
              process(rest, currentSymbolTable, scopedStmts) <+> stmt
            } else if (
              parentSymbolTable._1.contains(ident) || params.contains(ident)
            ) {
              val newTable =
                currentSymbolTable `merge` parentSymbolTable + (ident -> Symbol
                  .Variable(t))
              val newscoped = createSymbolTable(rest, newTable, errors) <+> stmt
              val newstmt = Stmt.Begin[SymbolTabled](newscoped)(newscoped.pos)
              SymbolTabled(newstmt :: Nil, currentSymbolTable)
            } else {
              process(
                rest,
                currentSymbolTable + (ident -> Symbol.Variable(t)),
                scopedStmts
              ) <+> stmt
            }

          case Stmt.Begin(sub: Raw) =>
            val newstmt = Stmt.Begin(
              createSymbolTable(
                sub,
                parentSymbolTable `merge` currentSymbolTable,
                errors
              )
            )(stmt.pos)
            process(rest, currentSymbolTable, scopedStmts) <+> newstmt

          case Stmt.While(e: Expr, sub: Raw) =>
            val newstmt = Stmt.While(
              e,
              createSymbolTable(
                sub,
                parentSymbolTable `merge` currentSymbolTable,
                errors
              )
            )(stmt.pos)
            process(rest, currentSymbolTable, scopedStmts) <+> newstmt

          case Stmt.If(e: Expr, x1: Raw, x2: Raw) =>
            val scope = parentSymbolTable `merge` currentSymbolTable
            val thenSymbolTable = createSymbolTable(x1, scope, errors)
            val elseSymbolTable = createSymbolTable(x2, scope, errors)
            process(rest, currentSymbolTable, scopedStmts) <+> Stmt.If(
              e,
              thenSymbolTable,
              elseSymbolTable
            )(stmt.pos)

          case _ =>
            process(rest, currentSymbolTable, scopedStmts) <+> stmt
        }
    }

    val res = process(
      originalStatements,
      (Map.empty, Map.empty),
      SymbolTabled(Nil, (Map.empty, Map.empty))
    )
    SymbolTabled(res.stmts, parentSymbolTable `merge` res.scope)
  }

}
