package wacc

import java.io.File
import parsley.{Result, Success, Failure}
import wacc.frontend.parser.parser
import wacc.error.WaccError
import wacc.util.ResultComposition
import wacc.frontend.symbol.symbol_table.symbol_table

def main(args: Array[String]): Unit = {
    args.headOption match {
        case Some(filename) => {
            compile(filename) match {
                case Success(tree) => println(tree)
                case Failure(err) => {
                    println(err.asStr)
                    System.exit(err.code)
                }
            }
        }
        case None => println("No input file provided.")
    }
}

def read(input: String): Result[WaccError, File] = Success(File(input))
 
def compile = read ->> parser.parse ->> symbol_table
def parse = read ->> parser.parse
