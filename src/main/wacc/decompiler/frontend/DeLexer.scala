package wacc.decompiler.frontend

import parsley.Parsley
import parsley.token.Basic
import parsley.token.Lexer
import parsley.token.descriptions._
import parsley.token.errors.ErrorConfig

/** Lexical description for the lexer, including identifier and space
  * descriptions.
  */
private val desc = LexicalDesc.plain.copy(
  nameDesc = NameDesc.plain.copy(
    // Variable name must start with a letter or an underscore
    identifierStart =
      Basic(c => c.isLetter || c == '_' || c == '.' || c == '@'),
    // Variable name can contain letters, digits or underscores
    identifierLetter =
      Basic(c => c.isLetterOrDigit || c == '_' || c == '.' || c == '@')
  ),
  spaceDesc = SpaceDesc.plain.copy(
    lineCommentStart = "#"
  ),
  textDesc = TextDesc.plain.copy(
    escapeSequences = EscapeDesc.plain.copy(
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
    graphicCharacter = Basic(c => c < 0x7f)
  )
)

/** Configuration for error handling in the lexer. */
private val errorConfig = new ErrorConfig {}

/** The lexer instance created with the given lexical description and error
  * configuration.
  */
private val lexer = Lexer(desc, errorConfig)

/** Helper function to expose the fully method of the lexer.
  * @param p
  *   The parser to apply.
  * @return
  *   The resulting parser.
  */
private def fully[A](p: Parsley[A]): Parsley[A] = lexer.fully(p)

/** Implicit symbols for the lexer. */
private val implicits = lexer.lexeme.symbol.implicits

/** Parser for decimal integers. */
private val int = lexer.lexeme.integer.decimal32

/** Parser for identifiers. */
private val label = lexer.lexeme.names.identifier

/** Parser for ASCII strings. */
private val asciz = lexer.lexeme.string.ascii
