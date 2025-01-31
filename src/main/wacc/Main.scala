package wacc

import scala.io.Source
import wacc.frontend.ast.AST
import wacc.frontend.parser.parser
import parsley.{Result, Success, Failure}
import wacc.frontend.symbol.symbol_table._

def main(args: Array[String]): Unit = {
    args.headOption match {
        case Some(filename) => System.exit(compile(filename)._1)
        case None => println("No input file provided.")
    }
}

def compile(file: String): (Int, Result[String, AST]) = {
    val source = Source.fromFile(file)
    val input = try source.mkString finally source.close()
    parser.parse(input) match {
        case x@Success(value) => (0, Success(symbol_table(value)))
        case x@Failure(err) => (100, x)
    }
}