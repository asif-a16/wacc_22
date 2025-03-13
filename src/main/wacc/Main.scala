package wacc

import parsley.{Result, Success, Failure}

import wacc.frontend.ast.{AST, ParseTree}
import wacc.frontend.parser.parser
import wacc.frontend.symbol.symbol_table.symbol
import wacc.frontend.typechecking.typecheck

import wacc.backend.codegen
import wacc.backend.prettyPrint
import wacc.backend.optimisation.Constants.fold

import wacc.decompiler.frontend.deparse
import wacc.decompiler.frontend.deparseString

import wacc.error._
import wacc.util._

import scala.io.Source
import java.io.File
import java.io.BufferedWriter
import java.io.FileWriter
import wacc.decompiler.backend.decodegen
import wacc.frontend.parser.parser.parseString

/** The main entry point for the WACC compiler.
  * @param args
  *   The command line arguments.
  */
def main(args: Array[String]): Unit = {
  val (options, files) = args.partition(arg => arg.startsWith("-"))

  files.headOption match {
    case Some(f) =>
      val optimizationLevel =
        if (options.contains("-O1")) 1
        else if (options.contains("-O0")) 0
        else 2

      if (options.contains("-d")) {
        decompile(f) match {
          case Success(tree) => writeToFile(destinationFile(f, "wacc"), tree)
          case Failure(err) =>
            println(err.map(_.asStr).mkString("\n\n"))
            System.exit(err(0).code)
        }
      } else {
        compile(f, optimizationLevel) match {
          case Success(tree) => writeToFile(destinationFile(f, "s"), tree)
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
private def read(input: String): Result[List[WaccError], File] = Success(
  File(input)
)

/** Creates an Errorable object.
  * @param x
  *   The value to wrap in an Errorable.
  * @tparam T
  *   The type of the value.
  * @return
  *   The Errorable object.
  */
private def make[T](x: T): Errorable[T] =
  Errorable(x, List.newBuilder[WaccError])

/** Creates an ErrorContext from the input file.
  * @param input
  *   The input file path (left) for source code (right).
  * @return
  *   The ErrorContext containing the filename and lines of the file.
  */
private def makectx(input: Either[String, String]): ErrorContext = input match {
  case Left(i) =>
    val file = Source.fromFile(i)
    val filename = i.split("/").last
    val lines =
      try file.getLines.toSeq
      finally file.close()
    ErrorContext(Some(filename), lines)
  case Right(i) =>
    val filename = "stdin"
    val lines = i.split("\n").toSeq
    ErrorContext(Some(filename), lines)
}

/** Performs semantic analysis on the given parse tree.
  * @param ctx
  *   The error context.
  * @param original
  *   The parse tree.
  * @return
  *   The result containing either the AST or a list of errors.
  */
private def semantic(
    input: Either[String, String]
)(original: ParseTree): Result[List[WaccError], AST] = {
  given ErrorContext = makectx(input)
  val sem = make(original) ->> symbol ->> typecheck

  sem.errors.result() match {
    case Nil => Success(sem.t)
    case v   => Failure(v)
  }
}

/** Converts the input file into an abstract syntax tree.
  * @param input
  *   The input file path.
  * @return
  *   The result containing either the AST or a list of errors.
  */
def analysis(i: String) = (read ->> parser.parse ->> semantic(Left(i)))(i)

/** Converts the input file into an abstract syntax tree.
  * @param input
  *   The input file path.
  * @return
  *   The result containing either the AST or a list of errors.
  */
def deanalysis(i: String) = (read ->> deparse)(i)

/** Compiles the given input string by performing analysis and code generation.
  *
  * @param i
  *   The input string to be compiled.
  * @param o
  *   The optimization level to use.
  * @return
  *   A Result containing either a list of WaccError objects in case of failure,
  *   or a pretty-printed string representation of the generated code in case of
  *   success.
  */
def compile(i: String, o: Int): Result[List[WaccError], String] =
  // TODO: (analysis ->> fold)(i) match {
  (analysis)(i) match {
    case Success(ast) =>
      
      Success(prettyPrint(codegen(ast, o > 0, o > 1)))
    case x @ Failure(err) => x
  }

/** Decompiles the given input string by performing analysis and converting it
  * back to source code.
  *
  * @param i
  *   The input string to be decompiled.
  * @return
  *   A Result containing either a list of WaccError objects in case of failure,
  *   or a pretty-printed string representation of the decompiled source code in
  *   case of success.
  */
def decompile(i: String): Result[List[WaccError], String] =
  deanalysis(i) match {
    case Success(ast) =>
      Success(decodegen(ast))
    case x @ Failure(err) => x
  }

def compileDecompileCompile(
    i: String,
    o: Int
): Result[List[WaccError], String] =
  compile(i, o) match {
    case Success(ast1) =>
      deparseString(ast1) match {
        case Success(ast2) =>
          parseString(decodegen(ast2)) match {
            case Success(ast3) =>
              semantic(Right(i))(ast3) match {
                case Success(ast4) =>
                  Success(prettyPrint(codegen(ast4, o > 0, o > 1)))
                case x @ Failure(err) =>
                  x
              }
            case x @ Failure(err) => x
          }
        case x @ Failure(err) => x
      }
    case x @ Failure(err) => x
  }

/** Writes the given content to a file with the specified filename.
  *
  * @param filename
  *   the name of the file to write to
  * @param content
  *   the content to write to the file
  * @return
  *   the filename of the file that was written to
  */
def writeToFile(filename: String, content: String): String = {
  val file = new File(filename)
  val bw = new BufferedWriter(new FileWriter(file))
  bw.write(content)
  bw.close()
  filename
}

/** Generates the destination file name based on the input file path.
  *
  * This function takes an input file path, extracts the file name, removes the
  * file extension, and appends ".s" to the resulting name.
  *
  * @param input
  *   The input file path as a string.
  * @return
  *   The destination file name with ".s" extension.
  */
def destinationFile(input: String, ext: String): String = {
  val filename = input.split("/").last
  val name = filename.split('.').head
  s"$name.$ext"
}
