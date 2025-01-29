package wacc.frontend.symbol

import wacc.frontend.parser.parse_tree.*
import wacc.frontend.parser.parse_tree.Scopeable.*
import scala.collection.mutable

object symbol_table {
  def symbol_table(original: Program[Raw]): Program[Scoped] = {
    val scope: Scope = mutable.Map()
    Program[Scoped](original.funcs.map { f =>
       Func[Scoped](f.t, f.ident, f.params, createScope(f.stmts, scope)) },
        createScope(original.stmts, scope))
  }

  def createScope(x: Raw, parent: Scope): Scoped = {
    ???
  //   val currentScope = parent.clone()
  //   val scopedStmts = x.map {
  //     case Stmt.Skip => Stmt.Skip
  //     case Stmt.Declare(t, ident, rvalue) =>
  //       currentScope(ident) = Symbol(t)
  //       Stmt.Declare(t, ident, rvalue).asInstanceOf[Stmt[Scoped]]
      
  //     case Stmt.Asgn(l, r) =>
  //       l match {
  //         case Expr.Identifier(ident) =>
  //           if (!parent.contains(ident)) {
  //             println(s"$ident where")
  //           }
  //       }
  //       Stmt.Asgn(l, r).asInstanceOf[Stmt[Scoped]]

  //     case Stmt.Read(l) => Stmt.Read(l).asInstanceOf[Stmt[Scoped]]
  //     case Stmt.Free(e) => Stmt.Free(e).asInstanceOf[Stmt[Scoped]]
  //     case Stmt.Return(e) => Stmt.Return(e).asInstanceOf[Stmt[Scoped]]
  //     case Stmt.Exit(e) => Stmt.Exit(e).asInstanceOf[Stmt[Scoped]]
  //     case Stmt.Print(e) => Stmt.Print(e).asInstanceOf[Stmt[Scoped]]
  //     case Stmt.Println(e) => Stmt.Println(e).asInstanceOf[Stmt[Scoped]]
  //     case Stmt.If(cond, thenBranch, elseBranch) =>
  //       val thenScope = createScope(thenBranch, parent)
  //       val elseScope = createScope(elseBranch, parent)
  //       Stmt.If(cond, thenScope, elseScope).asInstanceOf[Stmt[Scoped]]

  //     case Stmt.While(cond, body) =>
  //       val bodyScope = createScope(body, parent)
  //       Stmt.While(cond, bodyScope).asInstanceOf[Stmt[Scoped]]

  //     case Stmt.Begin(body) =>
  //       val bodyScope = createScope(body, parent)
  //       Stmt.Begin(bodyScope).asInstanceOf[Stmt[Scoped]]
  //   }
  //   return scopedStmts
  }
}