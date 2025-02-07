package wacc

import parsley.errors.ErrorBuilder
import parsley.errors.DefaultErrorBuilder

import scala.collection.mutable.Builder
import parsley.errors.tokenextractors.LexToken
import wacc.frontend.parser.lexer.nonlexeme._
import wacc.frontend.parser.parser.{arrayLiteral, pairLiteral}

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
    ErrorReport()

  class ErrorReport
      extends ErrorBuilder[List[WaccError.SyntaxError]]
      with LexToken {

    // override val trimToParserDemand = true

    /** @inheritdoc */
    override def build(
        pos: Position,
        source: Source,
        lines: ErrorInfoLines
    ): List[WaccError.SyntaxError] = {
      List(
        WaccError.SyntaxError(
          pos,
          source,
          indentAndUnlines(
            lines,
            2
          )
        )
      )
    }

    def tokens = Seq(
      integer.map(n => s"integer $n"),
      ident.map(v => s"identifier $v")
    ) ++ hardKeywords.map { k =>
      symbol(k).as(s"keyword $k")
    } ++ Seq(
      arrayLiteral.as("array literal"),
      pairLiteral.as("pair literal"),
      symbol(" ").as("")
    ) ++ Seq(
      symbol("(").as("opening parenthesis"),
      symbol(")").as("closing parenthesis")
    )

    private def indentAndUnlines(lines: Iterable[String], indent: Int): String =
      lines.mkString(" " * indent, "\n" + " " * indent, "")

    /** @inheritdoc */
    type Position = (Int, Int)

    /** @inheritdoc */
    type Source = Option[String]

    /** @inheritdoc */
    type ErrorInfoLines = Seq[String]

    /** @inheritdoc */
    override def pos(line: Int, col: Int): Position = (line, col)

    /** @inheritdoc */
    override def source(sourceName: Option[String]): Source = sourceName

    /** @inheritdoc */
    override def vanillaError(
        unexpected: UnexpectedLine,
        expected: ExpectedLine,
        reasons: Messages,
        lines: LineInfo
    ): ErrorInfoLines = {
      DefaultErrorBuilder.vanillaError(unexpected, expected, reasons, lines)
    }

    /** @inheritdoc */
    override def specializedError(
        msgs: Messages,
        lines: LineInfo
    ): ErrorInfoLines = DefaultErrorBuilder.specializedError(msgs, lines)

    /** @inheritdoc */
    type ExpectedItems = Option[String]

    /** @inheritdoc */
    type Messages = Seq[Message]

    /** @inheritdoc */
    override def combineExpectedItems(alts: Set[Item]): ExpectedItems =
      DefaultErrorBuilder.disjunct(alts)

    /** @inheritdoc */
    override def combineMessages(alts: Seq[Message]): Messages =
      DefaultErrorBuilder.combineMessages(alts)

    /** @inheritdoc */
    type UnexpectedLine = Option[String]

    /** @inheritdoc */
    type ExpectedLine = Option[String]

    /** @inheritdoc */
    type Message = String

    /** @inheritdoc */
    type LineInfo = Seq[String]

    /** @inheritdoc */
    override def unexpected(item: Option[Item]): UnexpectedLine =
      DefaultErrorBuilder.unexpected(item)

    /** @inheritdoc */
    override def expected(alts: ExpectedItems): ExpectedLine =
      DefaultErrorBuilder.expected(alts)

    /** @inheritdoc */
    override def reason(reason: String): Message =
      DefaultErrorBuilder.reason(reason)

    /** @inheritdoc */
    override def message(msg: String): Message =
      DefaultErrorBuilder.message(msg)

    /** @inheritdoc */
    override val numLinesBefore = DefaultErrorBuilder.NumLinesBefore

    /** @inheritdoc */
    override val numLinesAfter = DefaultErrorBuilder.NumLinesAfter

    /** @inheritdoc */
    override def lineInfo(
        line: String,
        linesBefore: Seq[String],
        linesAfter: Seq[String],
        lineNum: Int,
        errorPointsAt: Int,
        errorWidth: Int
    ): LineInfo = {
      Seq.concat(
        linesBefore.map('|' +: _),
        Seq(
          '|' +: line,
          '|' +: DefaultErrorBuilder.caretLine(errorPointsAt - 1, errorWidth)
        ),
        linesAfter.map('|' +: _)
      )
    }

    /** @inheritdoc */
    type Item = String

    /** @inheritdoc */
    type Raw = String

    /** @inheritdoc */
    type Named = String

    /** @inheritdoc */
    type EndOfInput = String

    /** @inheritdoc */
    override def raw(item: String): Raw = DefaultErrorBuilder.raw(item)

    /** @inheritdoc */
    override def named(item: String): Named = DefaultErrorBuilder.named(item)

    /** @inheritdoc */
    override val endOfInput: EndOfInput = DefaultErrorBuilder.EndOfInput
  }
}
