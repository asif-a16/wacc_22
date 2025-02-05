package wacc

import java.io.File
import parsley.{Result, Success, Failure}
import wacc.frontend.parser.parser
import wacc.error.WaccError
import wacc.util.ResultComposition
import wacc.util.ErrorableComposition
import wacc.frontend.symbol.symbol_table.symbol
import wacc.error.Errorable
import wacc.error.WaccError
import wacc.frontend.ast.ParseTree
import wacc.frontend.ast.AST
import wacc.frontend.typechecking.typecheck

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

def make[T](x: T): Errorable[T] = Errorable(x, List.newBuilder[WaccError])

def semantic(original: ParseTree): Result[List[WaccError], AST] = {
    val sem = make(original) ->> symbol ->> typecheck

    sem.errors.result() match {
        case Nil => Success(sem.t)
        case v => Failure(v)
    }
}
 
def compile = read ->> parser.parse ->> semantic
def parse = read ->> parser.parse
