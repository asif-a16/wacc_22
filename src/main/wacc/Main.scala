package wacc

import scala.io.Source
import java.io.File

import parsley.{Result, Success, Failure}

import wacc.frontend.ast.{AST, ParseTree}
import wacc.frontend.parser.parser
import wacc.frontend.symbol.symbol_table.symbol
import wacc.frontend.typechecking.typecheck
import wacc.error._
import wacc.util._

/** The main entry point for the WACC compiler.
  * @param args
  *   The command line arguments.
  */
def main(args: Array[String]): Unit = {
  args.headOption match {
    case Some(filename) => {
      compile(filename) match {
        case Success(tree) => println(tree)
        case Failure(err) =>
          println(err.map(_.asStr).mkString("\n\n"))
          System.exit(err(0).code)
      }
    }
    case None => println("No input file provided.")
  }
}

/** Reads the input file.
  * @param input
  *   The input file path.
  * @return
  *   The result containing either the file or a list of errors.
  */
def read(input: String): Result[List[WaccError], File] = Success(File(input))

/** Creates an Errorable object.
  * @param x
  *   The value to wrap in an Errorable.
  * @tparam T
  *   The type of the value.
  * @return
  *   The Errorable object.
  */
def make[T](x: T): Errorable[T] = Errorable(x, List.newBuilder[WaccError])

/** Performs semantic analysis on the given parse tree.
  * @param ctx
  *   The error context.
  * @param original
  *   The parse tree.
  * @return
  *   The result containing either the AST or a list of errors.
  */
def semantic(ctx: ErrorContext)(original: ParseTree): Result[List[WaccError], AST] = {
  val sem = make(original) ->> symbol(ctx) ->> typecheck(ctx)

  sem.errors.result() match {
    case Nil => Success(sem.t)
    case v   => Failure(v)
  }
}

/** Compiles the input file.
  * @param input
  *   The input file path.
  * @return
  *   The result containing either the parse tree or a list of errors.
  */
def compile(input: String) = {
  val file = Source.fromFile(input)
  val filename = input.split("/").last
  val lines = try file.getLines.toSeq finally file.close()
  val ctx = ErrorContext(Some(filename), lines)
  val parse = read ->> parser.parse ->> semantic(ctx)
  parse(input)
}
