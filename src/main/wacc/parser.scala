package wacc

import parsley.quick.{pure, manyN}
import parsley.{Parsley, Result}
import parsley.expr.{precedence, Ops, Prefix, InfixL, InfixN, InfixR}
import parsley.errors.ErrorBuilder


import lexer.{integer, ident, char, string, fully}
import lexer.implicits.implicitSymbol
import wacc.Expr.*

// import Type.*

object parser { //Err will need to be Int in the future
    def parse[Err: ErrorBuilder](input: String): Result[Err, Program] = parser.parse(input)
    private lazy val parser = fully(program)

    private lazy val program = Program(functions,stmts)

    private lazy val functions = pure(List.empty[Func])
    private lazy val function = ???
    private lazy val stmts = pure(List.empty[Stmt])
    private lazy val stmt = ???
    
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
    
    private lazy val arrayElem: Parsley[Expr] = ArrayElem(ident, manyN(1, "[" ~> expr <~ "]"))
}
