package wacc

import scala.io.Source
import wacc.frontend.parser.parse_tree.Program
import wacc.frontend.parser.parse_tree.Scopeable
import wacc.frontend.parser.parser
import parsley.{Result, Success, Failure}

def main(args: Array[String]): Unit = {
    args.headOption match {
        case Some(filename) => System.exit(compile(filename)._1)
        case None => println("No input file provided.")
    }
}

def read(file: String): String = {
    val source = Source.fromFile(file)
    val input = try source.mkString finally source.close()
    input
}

def parse(input: String): (Int, Result[String, Program[Scopeable.Raw]]) = {
    parser.parse(input) match {
        case x@Success(value) => (0, x)
        case x@Failure(err) => (100, x)
    }
}

def compile: String => (Int, Result[String, Program[Scopeable.Raw]]) = {
    parse compose read
}