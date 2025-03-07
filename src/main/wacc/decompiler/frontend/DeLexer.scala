package wacc.decompiler.frontend

import parsley.Parsley
import parsley.token.Lexer
import parsley.token.descriptions.LexicalDesc
import parsley.token.descriptions.SpaceDesc
import parsley.token.errors.ErrorConfig

private val desc = LexicalDesc.plain.copy(
  spaceDesc = SpaceDesc.plain.copy(
    lineCommentStart = "#"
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