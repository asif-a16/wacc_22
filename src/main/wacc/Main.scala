package wacc

import parsley.{Success, Failure}
import scala.io.Source

def finish(msg: Any, code: Int): Nothing = {
    println(msg)
    System.exit(code)
    throw new Exception("Unreachable")
}

def main(args: Array[String]): Unit = {
    args.headOption match {
        case Some(filename) => {
            val source = Source.fromFile(filename)
            val input = try source.mkString finally source.close()
            parser.parse(input) match {
                case Success(x) => finish(x, 0)
                case Failure(msg) => finish(msg, 100)
            }
        }
        case None => println("No input file provided.")
    }
}
