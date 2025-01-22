package wacc

import parsley.quick.*
import parsley.{Parsley, Result}
// import parsley.expr.chain
import parsley.errors.ErrorBuilder


// import lexer.implicits.implicitSymbol
import lexer.{integer, fully}

// import Type.*
// import Stmt.*
// import Expr.*

object parser { //Err will need to be Int in the future
    def parse[Err: ErrorBuilder](input: String): Result[Err, Program] = parser.parse(input)
    private lazy val parser = fully(program)

    private lazy val program = Program(functions,stmts)

    private lazy val functions = pure(List.empty[Func])
    private lazy val function = ???
    private lazy val stmts = pure(List.empty[Stmt])
    private lazy val stmt = ???
    private lazy val expr: Parsley[Expr] = ???
    private lazy val atom = ???

    //more defo needed
}
