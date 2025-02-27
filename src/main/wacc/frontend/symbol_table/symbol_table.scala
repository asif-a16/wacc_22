package wacc.frontend.symbol

import scala.language.implicitConversions

import wacc.frontend.ast._
import wacc.error._
import wacc.error.RedefinitionError

import wacc.frontend.ast.Type._
import wacc.frontend.ast.Stmt._
import wacc.frontend.ast.Expr._

object symbol_table {

  /** Creates the symbol table for the given parse tree.
    * @param ctx
    *   The error context.
    * @param original
    *   The parse tree.
    * @return
    *   The AST with the symbol table.
    */
  def symbol(
      ctx: ErrorContext
  )(original: Errorable[ParseTree]): Errorable[AST] = {
    given ErrorContext = ctx
    val funcTable = collectFunctionDefinitions(original)
    val funcSymbolTables = processFunctionBodies(original, funcTable)
    val mainSymbolTable = createSymbolTable(
      original.t.stmts.stmts,
      (Map.empty[Ident, Symbol.Variable], funcTable),
      original.errors
    )
    Errorable(Program(funcSymbolTables, mainSymbolTable), original.errors)
  }

  /** Collects the function definitions from the given parse tree.
    * @param original
    *   The parse tree.
    * @param ctx
    *   The error context.
    * @return
    *   The function table.
    */
  private def collectFunctionDefinitions(
      original: Errorable[ParseTree]
  )(using ctx: ErrorContext): Map[Ident, Symbol.Function] = {
    original.t.funcs.foldLeft(Map.empty[Ident, Symbol.Function]) { (acc, f) =>
      if (acc.contains(f.ident)) {
        original.errors ++= RedefinitionError.basic(
          f.ident,
          acc.keySet.filter(_ == f.ident).toList(0),
          false
        )
        acc
      } else {
        acc + (f.ident -> Symbol.Function(f.t, f.params.map(_.t)))
      }
    }
  }

  /** Processes the function bodies and creates the symbol tables for each
    * function.
    * @param original
    *   The parse tree.
    * @param funcTable
    *   The function table.
    * @param ctx
    *   The error context.
    * @return
    *   The list of functions with their symbol tables.
    */
  private def processFunctionBodies(
      original: Errorable[ParseTree],
      funcTable: Map[Ident, Symbol.Function]
  )(using ctx: ErrorContext): List[Func[SymbolTabled]] = {
    original.t.funcs.map { f =>
      val table = createSymbolTable(
        f.stmts,
        (
          f.params.foldLeft(Map.empty[Ident, Symbol.Variable]) { (acc, param) =>
            if (acc.contains(param.ident)) {
              original.errors ++= RedefinitionError.basic(
                param.ident,
                acc.keySet.filter(_ == param.ident).toList(0),
                true
              )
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
      Func(f.t, f.ident, f.params, table)(f.pos)
    }
  }

  /** Creates the symbol table for the given list of statements.
    * @param originalStatements
    *   The list of statements.
    * @param parentSymbolTable
    *   The parent symbol table.
    * @param errors
    *   The list of errors.
    * @param params
    *   The list of parameters.
    * @param ctx
    *   The error context.
    * @return
    *   The symbol table.
    */
  def createSymbolTable(
      originalStatements: List[Stmt[Raw]],
      parentSymbolTable: SymbolTable,
      errors: Errors,
      params: List[Ident] = Nil
  )(using ctx: ErrorContext): SymbolTabled = {

    /** Processes the given list of statements and creates the symbol table.
      * @param stmts
      *   The list of statements.
      * @param currentSymbolTable
      *   The current symbol table.
      * @param tabledStmts
      *   The tabled statements.
      * @return
      *   The symbol table.
      */
    def process(
        stmts: List[Stmt[Raw]],
        currentSymbolTable: SymbolTable,
        tabledStmts: SymbolTabled
    ): SymbolTabled = stmts match {
      case Nil => SymbolTabled(Nil, currentSymbolTable)
      case stmt :: rest =>
        stmt match {
          case Stmt.Declare(t: Type, ident: Ident, _) =>
            if (currentSymbolTable._1.contains(ident)) {
              errors ++= RedefinitionError.basic(
                ident,
                currentSymbolTable._1.keySet.filter(_ == ident).toList(0),
                true
              )
              process(rest, currentSymbolTable, tabledStmts) <+> stmt
            } else if (
              parentSymbolTable._1.contains(ident) || params.contains(ident)
            ) {
              val newTable =
                currentSymbolTable `merge` parentSymbolTable + (ident -> Symbol
                  .Variable(t))
              val newtabled = createSymbolTable(rest, newTable, errors) <+> stmt
              val newstmt = Stmt.Begin[SymbolTabled](newtabled)(newtabled.pos)
              if (isPrimitive(t))
                newstmt.redefiner = Some(ident)
              SymbolTabled(newstmt :: Nil, currentSymbolTable)
            } else {
              process(
                rest,
                currentSymbolTable + (ident -> Symbol.Variable(t)),
                tabledStmts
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
            process(rest, currentSymbolTable, tabledStmts) <+> newstmt

          case Stmt.While(e: Expr, sub: Raw) =>
            val newstmt = Stmt.While(
              e,
              createSymbolTable(
                sub,
                parentSymbolTable `merge` currentSymbolTable,
                errors
              )
            )(stmt.pos)
            process(rest, currentSymbolTable, tabledStmts) <+> newstmt

          case Stmt.If(e: Expr, x1: Raw, x2: Raw) =>
            val table = parentSymbolTable `merge` currentSymbolTable
            val thenSymbolTable = createSymbolTable(x1, table, errors)
            val elseSymbolTable = createSymbolTable(x2, table, errors)
            process(rest, currentSymbolTable, tabledStmts) <+> Stmt.If(
              e,
              thenSymbolTable,
              elseSymbolTable
            )(stmt.pos)

          case _ =>
            process(rest, currentSymbolTable, tabledStmts) <+> stmt
        }
    }

    val res = process(
      originalStatements,
      (Map.empty, Map.empty),
      SymbolTabled(Nil, (Map.empty, Map.empty))
    )
    SymbolTabled(res.stmts, parentSymbolTable `merge` res.table)
  }

}
