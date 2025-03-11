package wacc.frontend.parser

import scala.language.implicitConversions
import java.io.File

import parsley.quick.{atomic, many, some, eof, sepBy, notFollowedBy}
import parsley.{Parsley, Result, Failure}
import parsley.expr.{precedence, Ops, Prefix, InfixL, InfixN, InfixR, chain}

import parsley.errors.combinator._
import parsley.errors.patterns.PreventativeErrors
import parsley.errors.VanillaGen
import parsley.errors.VanillaGen.UnexpectedItem
import parsley.errors.VanillaGen.NamedItem

import wacc.frontend.parser.lexer.{integer, identifier, char, string, fully}
import wacc.frontend.parser.lexer.implicits.implicitSymbol
import wacc.frontend.ast._
import wacc.frontend.ast.Stmt._
import wacc.frontend.ast.Expr._
import wacc.frontend.ast.Type._

import wacc.error.WaccError
import wacc.error.WaccError.IOError
import scala.util.Success

object parser {

  /** This is the entry point for the parser. It takes a string and returns a
    * result containing either an error or a program.
    * @param file
    *   The file to parse.
    * @return
    *   The result of the parsing.
    */
  def parse(file: File): Result[List[WaccError], ParseTree] =
    parser.parseFile[List[WaccError]](file) match {
      case Success(y) => y
      case _          => Failure(List(IOError("Failed to parse file")))
    }

  /** Parses the given input string and returns a result containing either a
    * list of WaccErrors or a ParseTree.
    *
    * @param input
    *   The input string to be parsed.
    * @return
    *   A Result containing either a list of WaccErrors or a ParseTree.
    */
  def parseString(input: String): Result[List[WaccError], ParseTree] =
    parser.parse[List[WaccError]](input)

  private lazy val parser = fully(program)

  /** Recursive helper function to check if a statement is returning.
    * @param stmt
    *   The statement to check.
    * @return
    *   True if the statement is returning, false otherwise.
    */
  private def isReturning(stmt: Stmt[Raw]): Boolean = stmt match {
    case Return(_) | Exit(_) => true
    case If(_, t, e)         => t.exists(isReturning) && e.exists(isReturning)
    case Begin(b)            => b.exists(isReturning)
    case _                   => false
  }

  /** A program must begin with the keyword "begin" and end with "end".
    */
  private lazy val program: Parsley[Program[Raw]] =
    beginP ~> Program(functions, stmts("main program")) <~ endS <~ eofP

  // Prevent confusion with assignment
  private lazy val isFunction = notFollowedBy(anyType ~> ident ~> "=")
  private lazy val noFuncType = (ident ~> params ~> "is").preventativeExplain(
    "function definition missing type"
  )
  private lazy val functions: Parsley[List[Func[Raw]]] = many(function)

  /** Parses a function.
    */
  private lazy val function: Parsley[Func[Raw]] =
    noFuncType ~> isFunction ~> Func(
      anyType,
      ident,
      params,
      "is" ~> stmts("function").guardAgainst {
        // Make sure all functions have a return on all exit paths
        case raw if !isReturning(raw.stmts.last) =>
          Seq("function missing a return on all exit paths")
      }
    ) <~ endS

  private lazy val params =
    openP ~> sepBy(param, ",") <~ closeP.explain("parameter is missing type")

  /** Parses a parameter.
    */
  private lazy val param = Param(
    notFollowedBy(ident) ~> anyType.explain("missing parameter after \",\""),
    ident
  )

  private lazy val funcDecl =
    (anyType <~ ident <~ openP <~ sepBy(expr, ",") <~ closeP)

  /** Parses a list of statements.
    * @param t
    *   The type of the statements.
    * @return
    *   The list of statements.
    */
  private def stmts(t: String): Parsley[Raw] = Raw(
    sepBy(
      stmt,
      ";".hide <~ ";".preventativeExplain(
        "multiple consecutive `;` are not allowed"
      )
    ).guardAgainst {
      case raw if raw.isEmpty => Seq(s"empty $t body")
    }
  )

  /** Parses a statement.
    */
  private lazy val stmt: Parsley[Stmt[Raw]] = funcDecl.preventWith(
    new VanillaGen {
      override def unexpected(x: Type): UnexpectedItem =
        NamedItem("function declaration")
      override def reason(x: Type): Option[String] =
        Some("all functions must be declared at the top of the main block")
    },
    "assignment",
    "builtin call",
    "declaration",
    "if",
    "new scope",
    "read",
    "return",
    "skip",
    "while"
  ) ~> (
    "skip" #> Skip
      // | Continue <# "continue"
      | Declare(anyType, ident, assignment ~> rvalue)
      | Asgn(lvalue, assignment ~> rvalue)
      | Read("read" ~> lvalue)
      | Free("free" ~> expr)
      | Print("print" ~> expr)
      | Println("println" ~> expr)
      | Exit("exit" ~> expr)
      | Return("return" ~> expr)
      | If(
        ifStart ~> expr,
        ifThen ~> stmts("then"),
        ifElse ~> stmts("else")
      ) <~ ifFi
      | While(whileStart ~> expr, whileDo ~> stmts("while") <~ whileDone)
      | "begin" ~> Begin(stmts("scope")) <~ endS
  ).label("statement")

  private lazy val lvalue: Parsley[Expr] =
    arrayElem | Identifier(ident) | pairElem
  private lazy val rvalue: Parsley[Expr] =
    pairElem | arrayLiteral | pairLiteral | expr | functionCall

  /** Parses an expression.
    */
  private lazy val expr: Parsley[Expr] =
    precedence(
      // Make sure function calls are not used in expressions
      (ident ~> openP ~> sepBy(expr, ",") ~> closeP).preventativeExplain(
        "function call may not appear in expressions and must use \"call\""
      ) ~>

        // Make sure tuple extraction is not used in expressions
        pairElem.preventativeExplain(
          "tuple extraction is only allowed in assignments"
        ) ~>

        // Make sure arrays are not used in expressions
        arrayLiteral.preventativeExplain(
          "arrays can only appear in assignments"
        ) ~>

        // Make sure pair literals are not used in expressions
        pairLiteral.preventativeExplain(
          "pair literals can only appear in assignments"
        ) ~>

        IntLiteral(integer).label("integer literal"),
      BoolLiteral("true" #> true | "false" #> false).label("boolean literal"),
      CharLiteral(char).label("character literal"),
      StrLiteral(string).label("string literal"),
      PairLiteral <# "null",
      arrayElem,
      Identifier(ident),
      openP ~> expr <~ closeP
    )(
      Ops(Prefix)(
        Not <# "!",
        // We want to make sure we are not negating an integer,
        // since that should be handled by IntLiteral.
        notFollowedBy(integer) ~> (Neg <# "-".label("unary operator")),
        Len <# "len",
        Ord <# "ord",
        Chr <# "chr"
      ),
      Ops(InfixL)(Mul <# "*", Mod <# "%", Div <# "/"),
      Ops(InfixL)(Add <# "+", Sub <# "-".label("binary operator")),
      Ops(InfixN)(
        Greater <# ">",
        GreaterEq <# ">=",
        Less <# "<",
        LessEq <# "<="
      ),
      Ops(InfixN)(Eq <# "==", Neq <# "!="),
      Ops(InfixR)(And <# "&&"),
      Ops(InfixR)(Or <# "||")
    )
      .label("expression")
      .explain(
        "expressions may start with integer, string, character or boolean literals; identifiers; unary operators; null; or parentheses"
      )
      .explain(
        "in addition, expressions may contain array indexing operations; and comparison, logical, and arithmetic operators"
      )

  // Array elem must be atomic to prevent infinite recursion
  private lazy val arrayElem = atomic(
    ArrayElem(ident, some(arrIndexS ~> expr <~ arrIndexE))
  )

  private lazy val pairElem: Parsley[Expr] =
    ("fst" ~> Fst(lvalue) | "snd" ~> Snd(lvalue)).label("pair element")
  private lazy val functionCall =
    ("call" ~> Call(ident, openP ~> sepBy(expr, ",") <~ closeP))
      .label("function call")

  /** Parses any type.
    */
  private lazy val anyType: Parsley[Type] = chain.postfix(baseType | pairType)(
    TArray <# ("[".label("array type") ~> "]")
  )
    <~ "*".preventativeExplain("pointers are not supported in WACC")

  /** Parses a base type.
    */
  private lazy val baseType: Parsley[Type] =
    TInt <# "int"
      | TBool <# "bool"
      | TChar <# "char"
      | TString <# "string"

  /** Parses a pair type.
    */
  private lazy val pairType: Parsley[Type] =
    "pair" ~> openP ~> TPair(pairElemType <~ ",", pairElemType) <~ closeP

  /** Parses a pair element type.
    */
  private lazy val pairElemType = pairType.preventativeExplain(
    "pair types may not be nested in WACC"
  ) ~> "pair" #> TErasedPair | anyType

  private lazy val ident = Ident(identifier)

  private lazy val assignment = "=".label("assignment")
  private lazy val arrIndexS = "[".label("array index")
  private lazy val arrIndexE = "]"
  private lazy val ifStart = "if"
  private lazy val ifThen = "then".explain(
    "the condition of an if statement must be closed with `then`"
  )
  private lazy val ifElse =
    "else".explain("all if statements must have an else clause")
  private lazy val ifFi = "fi".explain("unclosed if statement")
  private lazy val whileStart = "while"
  private lazy val whileDo =
    "do".explain("the condition of a while loop must be closed with `do`")
  private lazy val whileDone = "done".explain("unclosed while loop")
  private lazy val endS = notFollowedBy(eof).explain(
    "a scope, function or the main body is unclosed"
  ) ~> "end"
  private lazy val beginP =
    "begin".explain("all programs must start with `begin`")
  private lazy val eofP =
    eof.explain("the program must end with `end`, with nothing following it")
  private lazy val openP = "("
  private lazy val closeP = ")"

  /** Parses an array literal.
    */
  lazy val arrayLiteral =
    ("[" ~> ArrayLiter(sepBy(expr, ",")) <~ "]").label("array literal")

  /** Parses a pair literal.
    */
  lazy val pairLiteral =
    ("newpair" ~> openP ~> NewPair(expr, "," ~> expr) <~ closeP)
      .label("pair literal")
}
