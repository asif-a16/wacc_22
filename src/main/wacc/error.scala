package wacc

import parsley.errors.ErrorBuilder
import parsley.errors.DefaultErrorBuilder
import parsley.errors.tokenextractors.TillNextWhitespace

object error {
  sealed abstract class ErrorType(val msg: String, val code: Int) {
    override def toString: String = msg
  }

  object ErrorType {
    case object IO extends ErrorType("IO error", 50)
    case object Syntax extends ErrorType("Syntax error", 100)
    case object Semantic extends ErrorType("Semantic error", 200)
  }

  case class CompilationError(errorType: ErrorType, message: String)
      extends Exception {
    override def toString: String = f"$errorType$message"
  }

  implicit val errorBuilder: ErrorBuilder[CompilationError] = new ErrorReport(
    ErrorType.Syntax
  )

  class ErrorReport(private val errorType: ErrorType)
      extends ErrorBuilder[CompilationError]
      with TillNextWhitespace {

    override val trimToParserDemand = true

    /** @inheritdoc */
    override def build(
        pos: Position,
        source: Source,
        lines: ErrorInfoLines
    ): CompilationError = {
      CompilationError(
        errorType,
        blockError(
          s"${source.fold("")(name => s" in $name")} (${pos._1}, ${pos._2})",
          lines,
          2
        )
      )
    }

    private def blockError(
        header: String,
        lines: Iterable[String],
        indent: Int
    ): String = s"$header:\n${indentAndUnlines(lines, indent)}"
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
      Seq.concat(linesBefore.map('|'+:_), Seq('|' +: line, '|' +: DefaultErrorBuilder.caretLine(errorPointsAt - 1, errorWidth)), linesAfter.map('|'+:_))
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
