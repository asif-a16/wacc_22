package wacc

import parsley.quick.{pure, atomic, manyN, sepBy1, sepBy}
import parsley.{Parsley, Result}
import parsley.expr.{precedence, Ops, Prefix, InfixL, InfixN, InfixR}
import parsley.errors.ErrorBuilder


import lexer.{integer, ident, char, string, fully}
import lexer.implicits.implicitSymbol
import wacc.Expr.*
import wacc.Stmt.*
import wacc.Type.*

object parser { //Err will need to be Int in the future
    def parse[Err: ErrorBuilder](input: String): Result[Err, Program] = parser.parse(input)
    private lazy val parser = fully(program)

    private lazy val program = "begin" ~> Program(functions,stmts) <~ "end"

    private lazy val functions = pure(List.empty[Func])
    private lazy val function = Func(anyType, ident, "(" ~> params <~ ")", "is" ~> stmt <~ "end")
    private lazy val params = sepBy1(param, ",")
    private lazy val param = Param(anyType, ident)

    private lazy val stmts = sepBy1(stmt, ";")
    private lazy val stmt: Parsley[Stmt] = "skip" #> Skip
        | Declare(anyType, ident, "=" ~> rvalue)
        | Asgn(lvalue, "=" ~> rvalue)
        | Read("read" ~> lvalue)
        | Free("free" ~> expr)
        | Return("return" ~> expr)
        | Exit("exit" ~> expr)
        | Print("print" ~> expr)
        | Println("println" ~> expr)
        | If("if" ~> expr, "then" ~> stmt, "else" ~> stmt)
        | While("while" ~> expr, "do" ~> stmt <~ "done")
        | "begin" ~> Begin(stmt) <~ "end"


    private lazy val lvalue: Parsley[Expr] = Identifier(ident) | arrayElem | pairElem
    private lazy val rvalue: Parsley[Expr] = expr
        | arrayLiteral
        | "newpair" ~> "(" ~> NewPair(expr, "," ~> expr) <~ ")"
        | pairElem
        | "call" ~> Call(ident, "(" ~> sepBy1(expr, ",") <~ ")")

    private lazy val expr: Parsley[Expr] = precedence(
        IntLiteral(integer),
        BoolLiteral("true" #> true | "false" #> false),
        CharLiteral("'" ~> char <~ "'"),
        StrLiteral("\"" ~> string <~ "\""),
        "null" #> PairLiteral,
        Identifier(ident),
        arrayElem,
        "(" ~> expr <~ ")"
    )(
        Ops(Prefix)(Not <# "!", Neg <# "-", Len <# "len", Ord <# "ord", Chr <# "chr"),
        Ops(InfixL)(Mul <# "*", Mod <# "%", Div <# "/"),
        Ops(InfixL)(Add <# "+", Sub <# "-"),
        Ops(InfixN)(Greater <# ">", GreaterEq <# ">=", Less <# "<", LessEq <# "<="),
        Ops(InfixN)(Eq <# "==", Neq <# "!="),
        Ops(InfixR)(And <# "&&"),
        Ops(InfixR)(Or <# "||")
    )
    
    private lazy val arrayElem = ArrayElem(ident, manyN(1, "[" ~> expr <~ "]"))
    private lazy val pairElem: Parsley[Expr] = "fst" ~> Fst(lvalue) | "snd" ~> Snd(lvalue)
    private lazy val arrayLiteral = "[" ~> ArrayLiter(sepBy(expr, ",")) <~ "]"

    private lazy val anyType: Parsley[Type] = baseType | arrayType | pairType
    private lazy val baseType = "int" #> TInt | "bool" #> TBool | "char" #> TChar | "string" #> TString
    private lazy val arrayType: Parsley[Type] = TArray(baseType | pairType)  <~ "[" <~ "]"
    private lazy val pairType = "pair" ~> "(" ~> TPair(pairElemType, "," ~> pairElemType) <~ ")"
    private lazy val pairElemType = baseType | arrayType | "pair" #> TErasedPair
}