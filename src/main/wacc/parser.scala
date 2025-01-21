package wacc

import parsley.{Parsley, Result}
import parsley.expr.chain

import lexer.implicits.implicitSymbol
import lexer.{integer, fully}

object parser {
    def parse(input: String): Result[Program, BigInt] = parser.parse(input)
    private lazy val parser = fully(program)

    private lazy val program = ???

    private lazy val functions = ???
    private lazy val function = ???
    private lazy val stmt: Parsley[Stmt] = ???
    private lazy val expr: Parsley[Expr] = ??
    private lazy val atom = ???

    //more defo needed
}
