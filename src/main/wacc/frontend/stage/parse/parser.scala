package wacc

import parsley.quick.{atomic, many, some, sepBy1, sepBy, lookAhead, notFollowedBy}
import parsley.{Parsley, Result}
import parsley.expr.{precedence, Ops, Prefix, InfixL, InfixN, InfixR, chain}
import parsley.errors.ErrorBuilder
import parsley.errors.combinator.*

import frontend.lexer.{integer, ident, char, string, fully}
import frontend.lexer.implicits.implicitSymbol
import frontend.syntax.*
import frontend.syntax.Expr.*
import frontend.syntax.Stmt.*
import frontend.syntax.Type.*
import wacc.frontend.lexer.escapedChar

object parser { // Err will need to be Int in the future
  def parse[Err: ErrorBuilder](input: String): Result[Err, Program] =
    parser.parse(input)
  private lazy val parser = fully(program)

  private lazy val program = "begin" ~> Program(functions, stmts) <~ "end"

  private def isReturning(stmt: Stmt): Boolean = stmt match {
    case Return(_) | Exit(_) => true
    case If(_, t, e) => t.exists(isReturning) && e.exists(isReturning)
    case Begin(b) => b.exists(isReturning)
    case _ => false
  }

  // TODO: Reconsider this atomic
  private lazy val functions = many(atomic(function))
  private lazy val function = Func(anyType, ident, "(" ~> params <~ ")", "is" ~> stmts.guardAgainst {
      case _ :+ stmt if !isReturning(stmt) => Seq("Cannot have a function without a return statement")
    }) <~ "end"

  private lazy val params = sepBy(param, ",")
  private lazy val param = Param(anyType, ident)

  private lazy val stmts = sepBy1(stmt, ";")
  private lazy val stmt: Parsley[Stmt] = "skip" #> Skip
    | Declare(anyType, ident, "=" ~> rvalue)
    | Asgn(lvalue, "=" ~> rvalue)
    | Read("read" ~> lvalue)
    | Free("free" ~> expr)
    | Print("print" ~> expr)
    | Println("println" ~> expr)
    | Exit("exit" ~> expr)
    | Return("return" ~> expr)
    | If("if" ~> expr, "then" ~> stmts, "else" ~> stmts) <~ "fi"
    | While("while" ~> expr, "do" ~> stmts <~ "done")
    | "begin" ~> Begin(stmts) <~ "end"

  private lazy val lvalue: Parsley[Expr] =
    atomic(arrayElem) | Identifier(ident) | pairElem
  private lazy val rvalue: Parsley[Expr] = expr
    | arrayLiteral
    | "newpair" ~> "(" ~> NewPair(expr, "," ~> expr) <~ ")"
    | pairElem
    | "call" ~> Call(ident, "(" ~> sepBy(expr, ",") <~ ")")

  private lazy val expr: Parsley[Expr] = precedence(
      IntLiteral(integer),
      BoolLiteral("true" #> true | "false" #> false),
      atomic(lookAhead("\'\\") ~> CharLiteral(escapedChar)), //atomic could be more precise
      CharLiteral(char),
      StrLiteral(string),
      "null" #> PairLiteral,
      atomic(arrayElem),
      Identifier(ident),
      "(" ~> expr <~ ")"
    )(
      Ops(Prefix)(
        Not <# "!",
        notFollowedBy(integer) ~> (Neg <# "-"),
        Len <# "len",
        Ord <# "ord",
        Chr <# "chr"
      ),
      Ops(InfixL)(Mul <# "*", Mod <# "%", Div <# "/"),
      Ops(InfixL)(Add <# "+", Sub <# "-"),
      Ops(InfixN)(Greater <# ">", GreaterEq <# ">=", Less <# "<", LessEq <# "<="),
      Ops(InfixN)(Eq <# "==", Neq <# "!="),
      Ops(InfixR)(And <# "&&"),
      Ops(InfixR)(Or <# "||")
    )

  private lazy val arrayElem = ArrayElem(ident, some("[" ~> expr <~ "]"))
  private lazy val pairElem: Parsley[Expr] =
    "fst" ~> Fst(lvalue) | "snd" ~> Snd(lvalue)
  private lazy val arrayLiteral = "[" ~> ArrayLiter(sepBy(expr, ",")) <~ "]"
  private lazy val anyType: Parsley[Type] =
    chain.postfix(baseType | pairType)(TArray <# ("[" ~> "]"))
  private lazy val baseType =
    "int" #> TInt | "bool" #> TBool | "char" #> TChar | "string" #> TString
  private lazy val pairType =
    "pair" ~> "(" ~> TPair(pairElemType <~ ",", pairElemType) <~ ")"
  private lazy val pairElemType = "pair" #> TErasedPair | anyType
}
