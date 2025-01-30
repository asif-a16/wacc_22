package wacc

import wacc.frontend.parser.parse_tree.Program
import wacc.frontend.parser.parse_tree.Scopeable
import wacc.frontend.parser.parser
import parsley.{Result, Success, Failure}
import wacc.frontend.symbol.symbol_table._
import java.io.File
import wacc.error._

def main(args: Array[String]): Unit = {
    args.headOption match {
        case Some(filename) => System.exit(compile(filename)._1)
        case None => println("No input file provided.")
    }
}

def read: String => File = File(_)

def parse(input: File): (Int, Result[CompilationError, Program[Scopeable.Raw]]) = {
    parser.parse[CompilationError](input) match {
        case scala.util.Success(y) => y match {
            case Success(x) => (0, Success(x))
            case Failure(err) => (100, Failure(err))
        }
        case _ => (300, Failure(CompilationError(ErrorType.IO, "Failed to parse file")))
    }
}

def compile: String => (Int, Result[CompilationError, Program[Scopeable.Raw]]) = {
    parse compose read
}