package wacc

import parsley.errors.ErrorBuilder

import scala.collection.mutable.Builder
import wacc.errorbuilder._
import wacc.frontend.ast._
import wacc.frontend.ast.Type._

object error {

  type Errors = Builder[WaccError, List[WaccError]]
  case class Errorable[T](t: T, val errors: Errors) {
    def +=(err: WaccError): Errorable[T] = {
      errors += err
      this
    }

    def ++=(errs: List[WaccError]): Errorable[T] = {
      errors ++= errs
      this
    }
  }

  case class ErrorContext(
      source: Option[String],
      lines: Seq[String]
  )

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
        extends SemanticError("Redefiniton", src, pos, error)
    case class TypeError(pos: Pos, src: Option[String], error: String)
        extends SemanticError("Type", src, pos, error)
    case class ScopeError(pos: Pos, src: Option[String], error: String)
        extends SemanticError("Scope", src, pos, error)
    case class FunctionCallError(pos: Pos, src: Option[String], error: String)
        extends SemanticError("Function call", src, pos, error)
    case class IllegalReturnError(pos: Pos, src: Option[String], error: String)
        extends SemanticError("Illegal return", src, pos, error)
  }

  implicit val errorBuilder: ErrorBuilder[List[WaccError.SyntaxError]] =
    SyntaxErrorBuilder()

  object TypeError {

    val b = TypeErrorBuilder()

    def basic(pos: (Int, Int), ex: String, un: String)(implicit
        ctx: ErrorContext
    ) = b.vanilla(
      Some(s"unexpected $un"),
      Some(s"expected $ex"),
      Seq()
    )(pos)

    def basic(pos: (Int, Int), ex: Type, un: Type)(implicit
        ctx: ErrorContext
    ): List[WaccError.TypeError] =
      basic(pos, ex.prettyPrint(0), un.prettyPrint(0))

    def basic(pos: (Int, Int), ex: Type, un: String)(implicit
        ctx: ErrorContext
    ): List[WaccError.TypeError] = basic(pos, ex.prettyPrint(0), un)

    def basic(pos: (Int, Int), ex: String, un: Type)(implicit
        ctx: ErrorContext
    ): List[WaccError.TypeError] = basic(pos, ex, un.prettyPrint(0))

    def special(pos: (Int, Int), reasons: String*)(implicit ctx: ErrorContext) =
      b.vanilla(None, None, reasons)(pos)

    def count(pos: (Int, Int), expected: Int, unexpected: Int)(implicit
        ctx: ErrorContext
    ) = b.vanilla(
      Some(s"size $unexpected"),
      Some(s"size $expected"),
      Seq()
    )(pos)
  }

  object ScopeError {
    val b = ScopeErrorBuilder()

    def basic(pos: (Int, Int), ident: String)(implicit
        ctx: ErrorContext
    ) = b.vanilla(
      None,
      None,
      Seq(s"variable $ident has not been declared in this scope")
    )(pos)

    def basic(ident: Ident)(implicit
        ctx: ErrorContext
    ): List[WaccError.ScopeError] = basic(ident.pos, ident.prettyPrint(0))

    def func(pos: (Int, Int), ident: String)(implicit
        ctx: ErrorContext
    ) = b.vanilla(
      None,
      None,
      Seq(s"function $ident has not been declared in this scope")
    )(pos)

    def func(ident: Ident)(implicit
        ctx: ErrorContext
    ): List[WaccError.ScopeError] = func(ident.pos, ident.prettyPrint(0))

    def advanced(ident: Ident, table: SymbolTable)(implicit ctx: ErrorContext) =
      b.vanilla(
        None,
        None,
        Seq(
          s"variable ${ident.prettyPrint(0)} has not been declared in this scope"
        ) ++
          (if (table._1.size > 0) Seq("relevant in-scope variables include:")
           else Seq()) ++
          (table._1 map {
            case (i, s)
                // We implement a lexicographical ordering of the positions of the identifiers
                if (i.pos._1 < ident.pos._1 || (i.pos._1 == ident.pos._2 && i.pos._2 < ident.pos._2)) =>
              s"\t${s.ty.prettyPrint(0)} ${i
                  .prettyPrint(0)} (declared on line ${i.pos._1})"
            case _ => ""
          }).filter(!_.isEmpty).toSeq
      )(ident.pos)
  }

  object RedefinitionError {
    val b = RedefinitionErrorBuilder()

    def basic(x: Ident, old: Ident, scoped: Boolean)(implicit
        ctx: ErrorContext
    ): List[WaccError.RedefinitionError] = b.vanilla(
      None,
      None,
      Seq(
        s"illegal redefinition of variable ${x.prettyPrint(0)}",
        "previously declared " + (if scoped then "(in this scope) "
                                  else "") + s"on line ${old.pos._1}"
      )
    )(x.pos)
  }

  object FunctionCallError {
    val b = FunctionCallErrorBuilder()

    def argCount(pos: Pos, name: Ident, got: Int, want: Int)(implicit
        ctx: ErrorContext
    ): List[WaccError.FunctionCallError] = b.vanilla(
      None,
      None,
      Seq(
        s"wrong number of arguments provided to function ${name.prettyPrint(0)}",
        s"unexpected $got arguments",
        s"expected $want arguments"
      )
    )(pos)
  }

  object IllegalReturnError {
    var b = IllegalReturnErrorBuilder()

    def basic(pos: Pos)(implicit ctx: ErrorContext) = b.vanilla(
      None,
      None,
      Seq("return outside of function is not allowed")
    )(pos)
  }
}
