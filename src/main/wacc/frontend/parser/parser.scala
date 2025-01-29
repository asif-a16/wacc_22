package wacc.frontend.parser

import parsley.quick.{atomic, many, some, sepBy1, sepBy, notFollowedBy}
import parsley.{Parsley, Result}
import parsley.expr.{precedence, Ops, Prefix, InfixL, InfixN, InfixR, chain}

import parsley.errors.ErrorBuilder
import parsley.errors.ErrorBuilder.{stringError => _, _}
import parsley.errors.tokenextractors.TillNextWhitespace
import parsley.errors.combinator._

import wacc.frontend.parser.lexer.{integer, ident, char, string, fully}
import wacc.frontend.parser.lexer.implicits.implicitSymbol
import wacc.frontend.parser.parse_tree.*
import wacc.frontend.parser.parse_tree.Expr.*
import wacc.frontend.parser.parse_tree.Stmt.*
import wacc.frontend.parser.parse_tree.Type.*
import wacc.frontend.parser.parse_tree.Scopeable.*
import java.io.File
import scala.util.Try
import parsley.errors.DefaultErrorBuilder

object parser {

  implicit val stringError: ErrorBuilder[String] = new DefaultErrorBuilder with TillNextWhitespace {
        override val trimToParserDemand = true
        override def build(pos: String, source: Option[String], lines: Seq[String]): String = "AAA"
    }

  /* This is the entry point for the parser. It takes a string and returns a
   * result containing either an error or a program.
  */
  def parse[Err: ErrorBuilder](input: File): Try[Result[Err, Program[Raw]]] = parser.parseFile(input)
  private lazy val parser = fully(program)

  // Recursive helper function to check if a statement is returning
  private def isReturning(stmt: Stmt[Raw]): Boolean = stmt match {
    case Return(_) | Exit(_) => true
    case If(_, t, e) => t.exists(isReturning) && e.exists(isReturning)
    case Begin(b) => b.exists(isReturning)
    case _ => false
  }

  // A program must begin with the keyword "begin" and end with "end"
  private lazy val program: Parsley[Program[Raw]] = "begin" ~> Program(functions, stmts) <~ "end"

  // TODO: Reconsider this atomic
  private lazy val functions: Parsley[List[Func[Raw]]] = many(atomic(function))
  private lazy val function: Parsley[Func[Raw]] = Func(anyType, ident, "(" ~> params <~ ")", "is" ~> stmts.guardAgainst {
      case _ :+ stmt if !isReturning(stmt) => Seq("Cannot have a function without a return statement")
    }) <~ "end"

  private lazy val params = sepBy(param, ",")
  private lazy val param = Param(anyType, ident)

  private lazy val stmts: Parsley[List[Stmt[Raw]]] = sepBy1(stmt, ";")
  private lazy val stmt: Parsley[Stmt[Raw]] = "skip" #> Skip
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
      CharLiteral(char),
      StrLiteral(string),
      "null" #> PairLiteral,
      atomic(arrayElem),
      Identifier(ident),
      "(" ~> expr <~ ")"
    )(
      Ops(Prefix)(
        Not <# "!",
        // We want to make sure we are not negating an integer,
        // since that should be handled by IntLiteral.
        notFollowedBy(integer) ~> (Neg <# "-"),
        Len <# "len",
        Ord <# "ord",
        Chr <# "chr"
      ),
      Ops(InfixL)(Mul <# "*".label("operator"), Mod <# "%".label("operator"), Div <# "/".label("operator")),
      Ops(InfixL)(Add <# "+".label("operator"), Sub <# "-".label("operator")),
      Ops(InfixN)(Greater <# ">".label("operator"), GreaterEq <# ">=".label("operator"), Less <# "<".label("operator"), LessEq <# "<=".label("operator")),
      Ops(InfixN)(Eq <# "==".label("operator"), Neq <# "!=".label("operator")),
      Ops(InfixR)(And <# "&&".label("operator")),
      Ops(InfixR)(Or <# "||".label("operator"))
    )

  private lazy val arrayElem = ArrayElem(ident, some("[" ~> expr <~ "]"))
  private lazy val pairElem: Parsley[Expr] = "fst" ~> Fst(lvalue) | "snd" ~> Snd(lvalue)
  private lazy val arrayLiteral = "[" ~> ArrayLiter(sepBy(expr, ",")) <~ "]"

  private lazy val anyType: Parsley[Type] = chain.postfix(baseType | pairType)(TArray <# ("[".label("array type") ~> "]"))
  private lazy val baseType =
      "int" #> TInt
    | "bool" #> TBool
    | "char" #> TChar
    | "string" #> TString
  private lazy val pairType = "pair" ~> "(" ~> TPair(pairElemType <~ ",", pairElemType) <~ ")"
  private lazy val pairElemType = "pair" #> TErasedPair | anyType
}
