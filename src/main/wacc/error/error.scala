package wacc

import parsley.errors.ErrorBuilder

import scala.collection.mutable.Builder
import wacc.errorbuilder._
import wacc.frontend.ast._
import wacc.frontend.ast.Type._

object error {

  type Errors = Builder[WaccError, List[WaccError]]

  /** Represents a value that can have associated errors.
    * @param t
    *   The value.
    * @param errors
    *   The list of errors.
    */
  case class Errorable[T](t: T, val errors: Errors) {

    /** Adds an error to the list of errors.
      * @param err
      *   The error to add.
      * @return
      *   The updated Errorable.
      */
    def +=(err: WaccError): Errorable[T] = {
      errors += err
      this
    }

    /** Adds a list of errors to the list of errors.
      * @param errs
      *   The errors to add.
      * @return
      *   The updated Errorable.
      */
    def ++=(errs: List[WaccError]): Errorable[T] = {
      errors ++= errs
      this
    }
  }

  /** Represents the context for an error.
    * @param source
    *   The source of the error.
    * @param lines
    *   The lines of the source code.
    */
  case class ErrorContext(
      source: Option[String],
      lines: Seq[String]
  )

  private type Pos = (Int, Int)

  /** Represents a WACC error.
    * @param name
    *   The name of the error.
    * @param code
    *   The error code.
    * @param source
    *   The source of the error.
    * @param Pos
    *   The position of the error.
    * @param err
    *   The error message.
    */
  abstract class WaccError(
      val name: String,
      val code: Int,
      val source: Option[String],
      val Pos: Option[Pos],
      val err: String
  ) {

    private def src: String = source.fold("")(name => s" in $name")

    /** Converts the error to a string.
      * @return
      *   The string representation of the error.
      */
    def asStr: String = Pos match {
      case Some(line, col) => s"$name error$src ($line, $col):\n$err"
      case None            => s"$name error: $err"
    }
  }

  /** Represents a semantic error in the WACC language.
    * @param name
    *   The name of the error.
    * @param source
    *   The source of the error.
    * @param _pos
    *   The position of the error.
    * @param err
    *   The error message.
    */
  abstract class SemanticError(
      override val name: String,
      override val source: Option[String],
      val _pos: Pos,
      override val err: String
  ) extends WaccError(name, 200, source, Some(_pos), err)

  object WaccError {

    /** Represents a syntax error in the WACC language. This is any error thrown
      * by the parser. Any errors are automatically built by Parsley.
      * @param pos
      *   The position of the error.
      * @param src
      *   The source of the error.
      * @param error
      *   The error message.
      */
    case class SyntaxError(pos: Pos, src: Option[String], error: String)
        extends WaccError("Syntax", 100, src, Some(pos), error)

    /** Represents an IO error in the WACC language. This occurs when the we
      * cannot read from the input file.
      * @param error
      *   The error message.
      */
    case class IOError(error: String)
        extends WaccError("IO", 300, None, None, error)

    /** Represents a redefinition error in the WACC language. This occurs if a
      * variable or function is defined with the same name as an already
      * existing one, considering scope.
      * @param pos
      *   The position of the error.
      * @param src
      *   The source of the error.
      * @param error
      *   The error message.
      */
    case class RedefinitionError(pos: Pos, src: Option[String], error: String)
        extends SemanticError("Redefiniton", src, pos, error)

    /** Represents a type error in the WACC language. This occurs during a
      * mismatch of types.
      * @param pos
      *   The position of the error.
      * @param src
      *   The source of the error.
      * @param error
      *   The error message.
      */
    case class TypeError(pos: Pos, src: Option[String], error: String)
        extends SemanticError("Type", src, pos, error)

    /** Represents a scope error in the WACC language. This occurs when a
      * variable or function is used without being declared in the current
      * scope.
      * @param pos
      *   The position of the error.
      * @param src
      *   The source of the error.
      * @param error
      *   The error message.
      */
    case class ScopeError(pos: Pos, src: Option[String], error: String)
        extends SemanticError("Scope", src, pos, error)

    /** Represents a function call error in the WACC language. This occurs when
      * a function is called with the wrong number of arguments.
      * @param pos
      *   The position of the error.
      * @param src
      *   The source of the error.
      * @param error
      *   The error message.
      */
    case class FunctionCallError(pos: Pos, src: Option[String], error: String)
        extends SemanticError("Function call", src, pos, error)

    /** Represents an illegal return error in the WACC language. This occurs
      * when a return statement is used outside of a function.
      * @param pos
      *   The position of the error.
      * @param src
      *   The source of the error.
      * @param error
      *   The error message.
      */
    case class IllegalReturnError(pos: Pos, src: Option[String], error: String)
        extends SemanticError("Illegal return", src, pos, error)

    /** Represents a DivBy0 error in the WACC language. This occurs when a (x/0)
      * or (x%0) expression is used.
      * @param pos
      *   The position of the error
      * @param src
      *   The source of the error
      * @param error
      */
    case class DivByZeroError(pos: Pos, src: Option[String])
        extends SemanticError("DivBy0", src, pos, "Division or Modulo by 0")

    case class ArithmeticError(pos: Pos, src: Option[String])
        extends SemanticError(
          "Arithmetic",
          src,
          pos,
          "Arithmetic error, e.g., integer under- or overflow"
        )

    /** Represents an illegal continue error in the WACC language. This occurs
      * when a continue statement is used outside of a loop.
      * @param pos
      *   The position of the error.
      * @param src
      *   The source of the error.
      * @param error
      *   The error message.
      */
    case class IllegalContinueError(
        pos: Pos,
        src: Option[String],
        error: String
    ) extends SemanticError("Illegal continue", src, pos, error)
  }

  given ErrorBuilder[List[WaccError.SyntaxError]] =
    SyntaxErrorBuilder()

  /*  Common error builders for Type errors. */
  object TypeError {

    val b = TypeErrorBuilder()

    /** Creates a basic type error, with a position, expected and unexpected
      * value.
      * @param pos
      *   The position of the error.
      * @param ex
      *   The expected type.
      * @param un
      *   The unexpected type.
      * @param ctx
      *   The error context.
      * @return
      *   A list of type errors.
      */
    def basic(pos: (Int, Int), ex: String, un: String)(using
        ctx: ErrorContext
    ) = b.vanilla(
      Some(s"unexpected $un"),
      Some(s"expected $ex"),
      Seq()
    )(using pos)

    /** Creates a basic type error, with a position, expected and unexpected
      * value.
      * @param pos
      *   The position of the error.
      * @param ex
      *   The expected type.
      * @param un
      *   The unexpected type.
      * @param ctx
      *   The error context.
      * @return
      *   A list of type errors.
      */
    def basic(pos: (Int, Int), ex: Type, un: Type)(using
        ctx: ErrorContext
    ): List[WaccError.TypeError] =
      basic(pos, ex.prettyPrint(0), un.prettyPrint(0))

    /** Creates a basic type error, with a position, expected and unexpected
      * value.
      * @param pos
      *   The position of the error.
      * @param ex
      *   The expected type.
      * @param un
      *   The unexpected type.
      * @param ctx
      *   The error context.
      * @return
      *   A list of type errors.
      */
    def basic(pos: (Int, Int), ex: Type, un: String)(using
        ctx: ErrorContext
    ): List[WaccError.TypeError] = basic(pos, ex.prettyPrint(0), un)

    /** Creates a basic type error, with a position, expected and unexpected
      * value.
      * @param pos
      *   The position of the error.
      * @param ex
      *   The expected type.
      * @param un
      *   The unexpected type.
      * @param ctx
      *   The error context.
      * @return
      *   A list of type errors.
      */
    def basic(pos: (Int, Int), ex: String, un: Type)(using
        ctx: ErrorContext
    ): List[WaccError.TypeError] = basic(pos, ex, un.prettyPrint(0))

    /** Creates a special type error, only using a position, and a sequence of
      * strings describing the reasons for the error.
      * @param pos
      *   The position of the error.
      * @param reasons
      *   The reasons for the error.
      * @param ctx
      *   The error context.
      * @return
      *   A list of type errors.
      */
    def special(pos: (Int, Int), reasons: String*)(using ctx: ErrorContext) =
      b.vanilla(None, None, reasons)(using pos)

    /** Creates a special type error, only using a position, an expected type,
      * and a sequence of strings describing the reasons for the error.
      * @param pos
      *   The position of the error.
      * @param ex
      *   The expected type.
      * @param reasons
      *   The reasons for the error.
      * @param ctx
      *   The error context.
      * @return
      *   A list of type errors.
      */
    def special(pos: (Int, Int), ex: Type, reasons: Seq[String])(using
        ctx: ErrorContext
    ) =
      b.vanilla(None, Some(s"expected ${ex.prettyPrint(0)}"), reasons)(using
        pos
      )
  }

  /*  Common error builders for Scope errors. */
  object ScopeError {
    val b = ScopeErrorBuilder()

    /** Creates a basic scope error, with a position and an identifier.
      * @param pos
      *   The position of the error.
      * @param ident
      *   The identifier that caused the error.
      * @param ctx
      *   The error context.
      * @return
      *   A list of scope errors.
      */
    def basic(pos: (Int, Int), ident: String)(using
        ctx: ErrorContext
    ) = b.vanilla(
      None,
      None,
      Seq(s"variable $ident has not been declared in this scope")
    )(using pos)

    /** Creates a basic scope error, with a position and an identifier inferred
      * from the Ident object.
      * @param ident
      *   The identifier that caused the error.
      * @param ctx
      *   The error context.
      * @return
      *   A list of scope errors.
      */
    def basic(ident: Ident)(using
        ctx: ErrorContext
    ): List[WaccError.ScopeError] = basic(ident.pos, ident.prettyPrint(0))

    /** Creates a function scope error, with a position and an identifier.
      * @param pos
      *   The position of the error.
      * @param ident
      *   The identifier that caused the error.
      * @param ctx
      *   The error context.
      * @return
      *   A list of scope errors.
      */
    def func(pos: (Int, Int), ident: String)(using
        ctx: ErrorContext
    ) = b.vanilla(
      None,
      None,
      Seq(s"function $ident has not been declared in this scope")
    )(using pos)

    /** Creates a function scope error, with a position and an identifier
      * inferred from the Ident object.
      * @param ident
      *   The identifier that caused the error.
      * @param ctx
      *   The error context.
      * @return
      *   A list of scope errors.
      */
    def func(ident: Ident)(using
        ctx: ErrorContext
    ): List[WaccError.ScopeError] = func(ident.pos, ident.prettyPrint(0))

    /** Creates an advanced scope error, providing a list of in-scope variables.
      * @param ident
      *   The identifier that caused the error.
      * @param table
      *   The symbol table.
      * @param ctx
      *   The error context.
      * @return
      *   A list of scope errors.
      */
    def advanced(ident: Ident, table: SymbolTable)(using ctx: ErrorContext) =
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
      )(using ident.pos)
  }

  /*  Common error builders for Redefinition errors. */
  object RedefinitionError {
    val b = RedefinitionErrorBuilder()

    /** Creates a basic redefinition error. This is used when a variable is
      * redefined in the same scope.
      * @param x
      *   The new identifier.
      * @param old
      *   The old identifier.
      * @param scoped
      *   Whether the error is scoped.
      * @param ctx
      *   The error context.
      * @return
      *   A list of redefinition errors.
      */
    def basic(x: Ident, old: Ident, scoped: Boolean)(using
        ctx: ErrorContext
    ): List[WaccError.RedefinitionError] = b.vanilla(
      None,
      None,
      Seq(
        s"illegal redefinition of variable ${x.prettyPrint(0)}",
        "previously declared " + (if scoped then "(in this scope) "
                                  else "") + s"on line ${old.pos._1}"
      )
    )(using x.pos)
  }

  /*  Common error builders for FunctionCall errors. */
  object FunctionCallError {
    val b = FunctionCallErrorBuilder()

    /** Creates a function call error for argument count mismatch. This is used
      * when the number of arguments provided to a function does not match the
      * number of arguments expected.
      * @param pos
      *   The position of the error.
      * @param name
      *   The name of the function.
      * @param got
      *   The number of arguments provided.
      * @param want
      *   The number of arguments expected.
      * @param ctx
      *   The error context.
      * @return
      *   A list of function call errors.
      */
    def argCount(pos: Pos, name: Ident, got: Int, want: Int)(using
        ctx: ErrorContext
    ): List[WaccError.FunctionCallError] = b.vanilla(
      None,
      None,
      Seq(
        s"wrong number of arguments provided to function ${name.prettyPrint(0)}",
        s"unexpected $got arguments",
        s"expected $want arguments"
      )
    )(using pos)
  }

  /*  Common error builders for IllegalReturn errors. */
  object IllegalReturnError {
    var b = IllegalReturnErrorBuilder()

    /** Creates an illegal return error. This is used when a return statement is
      * used outside of a function.
      * @param pos
      *   The position of the error.
      * @param ctx
      *   The error context.
      * @return
      *   A list of illegal return errors.
      */
    def basic(pos: Pos)(using ctx: ErrorContext) = b.vanilla(
      None,
      None,
      Seq("return outside of function is not allowed")
    )(using pos)
  }

  /*  Common error builders for IllegalContinue errors. */
  object IllegalContinueError {
    var b = IllegalContinueErrorBuilder()

    /** Creates an illegal continue error. This is used when a continue
      * statement is used outside of a loop.
      * @param pos
      *   The position of the error.
      * @param ctx
      *   The error context.
      * @return
      *   A list of illegal continue errors.
      */
    def basic(pos: Pos)(using ctx: ErrorContext) = b.vanilla(
      None,
      None,
      Seq("continue outside of loop is not allowed")
    )(using pos)
  }
}
