package wacc

import java.io.File
import parsley.{Result, Success, Failure}
import wacc.frontend.parser.parser
import wacc.error.WaccError
import wacc.util.ResultComposition
import wacc.frontend.symbol.symbol_table.symbol
import wacc.frontend.semantic

def main(args: Array[String]): Unit = {
    args.headOption match {
        case Some(filename) => {
            compile(filename) match {
                case Success(tree) => println(tree)
                case Failure(err) => {
                    println(err.map(_.toString).mkString("\n"))
                    System.exit(err(0).code)
                }
            }
        }
        case None => println("No input file provided.")
    }
}

def read(input: String): Result[List[WaccError], File] = Success(File(input))
 
def compile = read ->> parser.parse ->> symbol ->> semantic
def parse = read ->> parser.parse
