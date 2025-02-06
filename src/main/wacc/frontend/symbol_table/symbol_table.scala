package wacc.frontend.symbol

import wacc.frontend.ast._
import wacc.error.WaccError
import wacc.error.Errors
import wacc.error.Errorable
import wacc.error.WaccError.RedefinitionError

object symbol_table {
  def symbol(original: Errorable[ParseTree]): Errorable[AST] = {
    // First collect all function definitions
    val funcTable = original.t.funcs.foldLeft(Map.empty[Ident, Symbol.Function]) { (acc, f) =>
      if (acc.contains(f.ident)) {
        original.errors += RedefinitionError(
          f.ident.pos,
          None,
          s"Redefinition error of function ${f.ident}"
        )
        acc
      } else {
        acc + (f.ident -> Symbol.Function(f.t, f.params.map(_.t)))
      }
    }

    // Then process function bodies with complete funcTable
    val funcSymbolTables = original.t.funcs.map { f =>
      val scope = createSymbolTable(
        f.stmts,
        (
          f.params.foldLeft(Map.empty[Ident, Symbol.Variable]) { (acc, param) =>
            if (acc.contains(param.ident)) {
              original.errors += RedefinitionError(
                param.ident.pos,
                None,
                s"Redefinition error of parameter ${param.ident}"
              )
              acc
            } else {
              acc + (param.ident -> Symbol.Variable(param.t))
            }
          },
          funcTable // Use complete funcTable here
        ),
        original.errors,
        f.params.map(_.ident)
      )
      Func(f.t, f.ident, f.params, scope)(f.pos)
    }

    val mainSymbolTable = createSymbolTable(
      original.t.stmts,
      (Map.empty[Ident, Symbol.Variable], funcTable), // Use complete funcTable here
      original.errors
    )
    Errorable(Program(funcSymbolTables, mainSymbolTable), original.errors)
  }

  def createSymbolTable(
      originalStatements: List[Stmt[Raw]],
      parentSymbolTable: SymbolTable,
      errors: Errors,
      params: List[Ident] = Nil
  ): SymbolTabled = {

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
              if (params.contains(ident)) {
                // Then we are redefining a parameter
                process(
                  rest,
                  currentSymbolTable + (ident -> Symbol.Variable(t)),
                  scopedStmts) <+> stmt
              } else {
                errors += RedefinitionError(
                  ident.pos,
                  None,
                  s"Redefinition error of $ident with symbol table $currentSymbolTable"
                )
                process(rest, currentSymbolTable, scopedStmts) <+> stmt
              }
            } else if (parentSymbolTable._1.contains(ident)) {
              val newscope: SymbolTable =
                (parentSymbolTable `merge` currentSymbolTable)
              val newscoped = createSymbolTable(rest, newscope, errors)
              val newstmt = Stmt.Begin[SymbolTabled](newscoped)(newscoped.pos)
              SymbolTabled(newstmt :: Nil, newscope)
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
