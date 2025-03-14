package wacc.errorbuilder

import parsley.errors.ErrorBuilder
import parsley.errors.tokenextractors.LexToken
import parsley.errors.DefaultErrorBuilder

import wacc.error.WaccError
import wacc.error.WaccError._
import wacc.error.ErrorContext
import wacc.frontend.parser.lexer.nonlexeme._
import wacc.frontend.parser.parser.{arrayLiteral, pairLiteral}

/** Builds syntax errors for the WACC language.
  * @See
  *   [[SyntaxError]]
  */
class SyntaxErrorBuilder extends WaccErrorBuilder(SyntaxError.apply)

/** Builds type errors for the WACC language.
  * @See
  *   [[TypeError]]
  */
class TypeErrorBuilder extends WaccErrorBuilder(TypeError.apply)

/** Builds scope errors for the WACC language.
  * @See
  *   [[ScopeError]]
  */
class ScopeErrorBuilder extends WaccErrorBuilder(ScopeError.apply)

/** Builds redefinition errors for the WACC language.
  * @See
  *   [[RedefinitionError]]
  */
class RedefinitionErrorBuilder extends WaccErrorBuilder(RedefinitionError.apply)

/** Builds function call errors for the WACC language.
  * @See
  *   [[FunctionCallError]]
  */
class FunctionCallErrorBuilder extends WaccErrorBuilder(FunctionCallError.apply)

/** Builds illegal return errors for the WACC language.
  * @See
  *   [[IllegalReturnError]]
  */
class IllegalReturnErrorBuilder
    extends WaccErrorBuilder(IllegalReturnError.apply)

/** Builds illegal continue errors for the WACC language.
  * @See
  *   [[IllegalContinueError]]
  */
class IllegalContinueErrorBuilder
    extends WaccErrorBuilder(IllegalContinueError.apply)

/** Abstract base class for building WACC errors.
  * @tparam T
  *   The type of the WACC error.
  * @param make
  *   The function to create the error.
  */
private abstract class WaccErrorBuilder[T <: WaccError](
    val make: ((Int, Int), Option[String], String) => T
) extends ErrorBuilder[List[T]]
    with LexToken {

  /** Builds a vanilla error.
    * @param unexpected
    *   The unexpected token.
    * @param expected
    *   The expected token.
    * @param reasons
    *   The reasons for the error.
    * @param pos
    *   The position of the error.
    * @param ctx
    *   The error context.
    * @return
    *   The list of errors.
    */
  def vanilla(
      unexpected: Option[String],
      expected: Option[String],
      reasons: Seq[String]
  )(using pos: (Int, Int), ctx: ErrorContext): List[T] = {
    build(
      pos,
      ctx.source,
      vanillaError(unexpected, expected, reasons, createLineInfo)
    )
  }

  private val before = DefaultErrorBuilder.NumLinesBefore
  private val after = DefaultErrorBuilder.NumLinesAfter

  /** Creates line information for the error.
    * @param pos
    *   The position of the error.
    * @param ctx
    *   The error context.
    * @return
    *   The line information.
    */
  def createLineInfo(using pos: (Int, Int), ctx: ErrorContext): LineInfo =
    pos match {
      case (0, 0) => throw Exception("missing position information")
      case (line, col) if ctx.lines.length >= line =>
        lineInfo(
          ctx.lines(line - 1),
          ctx.lines.slice(math.max(line - before - 1, 0), line - 1),
          ctx.lines.slice(line, math.min(line + after, ctx.lines.length)),
          line,
          col - 1,
          1
        )
      case _ => Seq("Position information out of bounds")
    }

  /** @inheritdoc */
  override def build(
      pos: Position,
      source: Source,
      lines: ErrorInfoLines
  ): List[T] = {
    List(
      make(
        pos,
        source,
        indentAndUnlines(
          lines,
          2
        )
      )
    )
  }

  /** The list of tokens for the error.
    */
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
