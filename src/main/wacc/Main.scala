package wacc

import parsley.{Success, Failure}
import scala.io.Source


def main(args: Array[String]): Unit = {
    args.headOption match {
        case Some(filename) => System.exit(compile(filename))
        case None => println("No input file provided.")
    }
}

def compile(file: String): Int = {
    val source = Source.fromFile(file)
    val input = try source.mkString finally source.close()
    parser.parse(input) match {
        case Success(x) => {
            // println(x)
            0
        }
        case Failure(msg) => {
            println(msg)
            100
        }
    }
}