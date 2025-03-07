package wacc.decompiler.frontend

import parsley.Parsley
import parsley.token.Basic
import parsley.token.Lexer
import parsley.token.descriptions._
import parsley.token.errors.ErrorConfig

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
    )
  )
)

private val errorConfig = new ErrorConfig {}

private val lexer = Lexer(desc, errorConfig)

/** Helper function to expose the fully method of the lexer.
  * @param p
  *   The parser to apply.
  * @return
  *   The resulting parser.
  */
private def fully[A](p: Parsley[A]): Parsley[A] = lexer.fully(p)

private val implicits = lexer.lexeme.symbol.implicits

private val int = lexer.lexeme.integer.decimal32

private val label = lexer.lexeme.names.identifier

private val asciz = lexer.lexeme.string.ascii
