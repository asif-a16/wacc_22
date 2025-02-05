package wacc.frontend.symbol

import wacc.frontend.ast.*
import wacc.error.WaccError
import parsley.Result
import parsley.Failure
import parsley.Success
import wacc.error.SemanticError
import wacc.error.WaccError.RedefinitionError
import scala.collection.mutable.Builder

object symbol_table {
 

  def symbol(original: ParseTree): Result[List[SemanticError], AST] = {
    
    val errors = List.newBuilder[SemanticError] 
    val ret = symbol_table(original, errors)
    errors.result() match {
      case Nil => Success(ret)
      case x =>
        x.foreach(println)
        Failure(x)
    }
  }

  def symbol_table(original: ParseTree, errors: Builder[SemanticError, List[SemanticError]]): AST = {
    val funcScopes = original.funcs.map { f =>
      val scope = createScope(f.stmts, f.params.map(p => p.ident -> Symbol(p.t)).toMap, errors)
      Func(f.t, f.ident, f.params, scope)
    }

    val mainScope = createScope(original.stmts, Map(), errors)
    Program(funcScopes, mainScope)
  }

  def createScope(originalStatements: List[Stmt[Raw]], parentScope: Scope, errors: Builder[SemanticError, List[SemanticError]]): Scoped = {

    @annotation.tailrec
    def process(stmts: List[Stmt[Raw]], currentScope: Scope, scopedStmts: Scoped): Scoped = stmts match {
      case Nil => Scoped(Nil, currentScope)
      case stmt :: rest =>
        stmt match {
        case Stmt.Declare(t: Type, ident: String, _) => 
          if (currentScope.contains(ident)) {
            errors += RedefinitionError((0, 0), None, s"Redefinition error of $ident with symbol table $currentScope")
            process(rest, currentScope, scopedStmts <+> stmt)
          } else if (parentScope.contains(ident)) {
            val newscope = parentScope ++ currentScope
            val newscoped = createScope(rest, newscope, errors)
            val newstmt = Stmt.Begin[Scoped](newscoped)
            Scoped(newstmt :: Nil, newscope)
          } else {
            process(rest, currentScope + (ident -> Symbol(t)), scopedStmts <+> stmt)
          }
        
        case Stmt.Begin(sub: Raw) =>
          val newstmt = Stmt.Begin(createScope(sub, parentScope ++ currentScope, errors))
          process(rest, currentScope, scopedStmts <+> newstmt)

        case Stmt.While(e: Expr, sub: Raw) =>
          val newstmt = Stmt.While(e, createScope(sub, parentScope ++ currentScope, errors))
          process(rest, currentScope, scopedStmts <+> newstmt)

        case Stmt.If(e: Expr, x1: Raw, x2: Raw) =>
          val scope = parentScope ++ currentScope
          val thenScope = createScope(x1, scope, errors)
          val elseScope = createScope(x2, scope, errors)
          process(rest, currentScope, scopedStmts <+> Stmt.If(e, thenScope, elseScope))

        case _ =>
          process(rest, currentScope, scopedStmts <+> stmt)
      }
    }

    val real = process(originalStatements, Map.empty, Scoped(Nil, Map.empty))
    Scoped(real.s, parentScope ++ real.scope)
  }

}
