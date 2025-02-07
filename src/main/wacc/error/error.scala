package wacc

import parsley.errors.ErrorBuilder

import scala.collection.mutable.Builder
import wacc.frontend.parser.lexer.nonlexeme._
import wacc.errorbuilder.SyntaxErrorBuilder
import wacc.errorbuilder.TypeErrorBuilder
import wacc.frontend.ast.Type

object error {

  type Errors = Builder[WaccError, List[WaccError]]
  case class Errorable[T](t: T, val errors: Errors)

  private type Pos = (Int, Int)

  abstract class WaccError(
      val name: String,
      val code: Int,
      val source: Option[String],
      val Pos: Option[Pos],
      val err: String
  ) {

    private def src: String = source.fold("")(name => s" in $name")

    def asStr: String = Pos match {
      case Some(line, col) => s"$name error$src ($line, $col):\n$err"
      case None            => s"$name error: $err"
    }
  }

  abstract class SemanticError(
      override val name: String,
      override val source: Option[String],
      val _pos: Pos,
      override val err: String
  ) extends WaccError(name, 200, source, Some(_pos), err)

  object WaccError {
    case class SyntaxError(pos: Pos, src: Option[String], error: String)
        extends WaccError("Syntax", 100, src, Some(pos), error)
    case class IOError(error: String)
        extends WaccError("IO", 300, None, None, error)
    case class RedefinitionError(pos: Pos, src: Option[String], error: String)
        extends SemanticError("RedefinitonError", src, pos, error)
    case class TypeError(pos: Pos, src: Option[String], error: String)
        extends SemanticError("TypeError", src, pos, error)
    case class UndeclaredError(pos: Pos, src: Option[String], error: String)
        extends SemanticError("UndeclaredError", src, pos, error)
    case class IllegalReturn(pos: Pos, src: Option[String], error: String)
        extends SemanticError("IllegalReturn", src, pos, error)
    case class IllegalArguments(pos: Pos, src: Option[String], error: String)
        extends SemanticError("IllegalArguments", src, pos, error)
    case class AssignmentError(pos: Pos, src: Option[String], error: String)
        extends SemanticError("AssignmentError", src, pos, error)
  }

  implicit val errorBuilder: ErrorBuilder[List[WaccError.SyntaxError]] =
    SyntaxErrorBuilder()

  object TypeError {

    val builder = TypeErrorBuilder()

    def basic(pos: (Int, Int), expected: String, unexpected: Type) = {
      builder.build(
        pos,
        None,
        builder.vanillaError(Some(s"unexpected ${unexpected.prettyPrint(0)}"), Some(s"expected $expected"), Seq(), Seq())
      )
    }

    def special(pos: (Int, Int), reason: String) = {
      builder.build(
        pos,
        None,
        builder.vanillaError(None, None, Seq(reason), Seq())
      )
    }

    def count(pos: (Int, Int), expected: Int, unexpected: Int) = {
      builder.build(
        pos,
        None,
        builder.vanillaError(Some(s"size $unexpected"), Some(s"size $expected"), Seq(), Seq())
      )
    }

  }
}
