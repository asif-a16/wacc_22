package wacc.frontend.parser

import parsley.Parsley
import parsley.token.{Lexer, Basic, Unicode}
import parsley.token.descriptions.*
import parsley.token.errors.*

object lexer {

  /** The set of all unary operators.
    */
  private def isValidChar(char: Int) =
    char >= ' ' && char != '\'' && char != '\"' && char != '\\'

  /** The set of all unary operators.
    */
  private val unaryOperators = Set("!", "-")

  /** The set of all unary keywords. (These are also operators, but we will
    * parse them differently.
    */
  private val unaryKeywords = Set("len", "ord", "chr")

  /* The set of all binary operators. */
  private val binaryOperators = Set(
    "&&",
    "||",
    "==",
    "!=",
    ">",
    ">=",
    "<",
    "<=",
    "+",
    "-",
    "*",
    "/",
    "%"
  )

  /* The set of all generic keywords. */
  private val genericKeywords = Set(
    "begin",
    "end",
    "skip",
    "read",
    "free",
    "return",
    "exit",
    "print",
    "println",
    "if",
    "then",
    "else",
    "fi",
    "while",
    "do",
    "done",
    "newpair",
    "call",
    "fst",
    "snd",
    "null",
    "int",
    "bool",
    "char",
    "string",
    "pair",
    "true",
    "false",
    "perpetuate"
  )

  /* The lexical description for the WACC language. */
  private val desc = LexicalDesc.plain.copy(
    nameDesc = NameDesc.plain.copy(
      // Variable name must start with a letter or an underscore
      identifierStart = Basic(c => c.isLetter || c == '_'),
      // Variable name can contain letters, digits or underscores
      identifierLetter = Basic(c => c.isLetterOrDigit || c == '_')
    ),
    spaceDesc = SpaceDesc.plain.copy(
      // Commens start with a #
      lineCommentStart = "#"
    ),
    symbolDesc = SymbolDesc.plain.copy(
      // Here we define the operators and keywords that are valid in WACC
      hardOperators = unaryOperators ++ binaryOperators,
      hardKeywords = genericKeywords ++ unaryKeywords
    ),
    textDesc = TextDesc.plain.copy(
      escapeSequences = EscapeDesc.plain.copy(
        // Here we define the escape sequences that are valid in WACC
        escBegin = '\\',
        literals = Set('\'', '"', '\\'),
        mapping = Map(
          "0" -> 0x0000,
          "b" -> 0x0008,
          "t" -> 0x0009,
          "n" -> 0x000a,
          "f" -> 0x000c,
          "r" -> 0x000d
        )
      ),
      // We define the valid characters for a string
      graphicCharacter = Unicode(isValidChar)
    )
  )

  /* The error configuration for the lexer. */
  private val errorConfig = new ErrorConfig {

    /* Provide a label for each symbol. */
    override def labelSymbol: Map[String, LabelWithExplainConfig] =
      (unaryKeywords ++ unaryOperators)
        .map(_ -> Label("unary operator"))
        .toMap ++
        binaryOperators.map(_ -> Label("binary operator")).toMap

    /* Provide a custom label for integer literals. */
    override def labelIntegerSignedDecimal: LabelWithExplainConfig = Label(
      "integer"
    )

    /* Provide a error message out of bounds for integer literals. */
    override def filterIntegerOutOfBounds(
        min: BigInt,
        max: BigInt,
        nativeRadix: Int
    ): FilterConfig[BigInt] = new SpecializedMessage[BigInt] {
      def message(n: BigInt) = Seq(n match {
        case n if n < min => s"literal $n is smaller than min value of $min"
        case n if n > max => s"literal $n is larger than max value of $max"
        case _            => ""
      })
    }

    /* Provide a custom label for invalid escape characters. */
    override def labelEscapeEnd: LabelWithExplainConfig = LabelAndReason(
      "valid escape sequences are: \\', \\\", \\\\, \\0, \\b, \\t, \\n, \\f, \\r",
      "end of escape sequence"
    )

    override def verifiedCharBadCharsUsedInLiteral: VerifiedBadChars =
      BadCharsReason(
        Map(
          '"'.toInt -> "double quote must be escaped as `\\\"`",
          '\''.toInt -> "single quote must be escaped as `\\'`",
          '\\'.toInt -> "backslash must be escaped as `\\\\`"
        )
      )

    /* Some custom labels for literals. */
    override def labelIntegerNumberEnd: LabelConfig = Label("end of integer")
    override def labelCharAsciiEnd: LabelConfig = Label(
      "end of character literal"
    )
    override def labelStringAsciiEnd(
        multi: Boolean,
        raw: Boolean
    ): LabelConfig = Label("end of string literal")
    override def labelStringCharacter: LabelConfig = Hidden
  }

  private val lexer = Lexer(desc, errorConfig)

  /** Parses an integer.
    */
  val integer = lexer.lexeme.integer.decimal32

  /** Parses a character.
    */
  val char = lexer.lexeme.character.ascii

  /** Parses a string.
    */
  val string = lexer.lexeme.string.ascii

  /** Parses an identifier.
    */
  val identifier = lexer.lexeme.names.identifier

  /** Implicit symbols.
    */
  val implicits = lexer.lexeme.symbol.implicits

  object nonlexeme {
    val integer = lexer.nonlexeme.integer.decimal32
    val ident = lexer.nonlexeme.names.identifier
    val symbol = lexer.nonlexeme.symbol
    val hardKeywords = desc.symbolDesc.hardKeywords
  }

  /** Helper function to expose the fully method of the lexer.
    * @param p
    *   The parser to apply.
    * @return
    *   The resulting parser.
    */
  def fully[A](p: Parsley[A]): Parsley[A] = lexer.fully(p)
}
