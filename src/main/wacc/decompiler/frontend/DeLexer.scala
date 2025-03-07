
package wacc.decompiler.frontend

import parsley.Parsley
import parsley.token.Lexer
import parsley.token.descriptions.LexicalDesc
import parsley.token.descriptions.SpaceDesc
import parsley.token.errors.ErrorConfig

object DeLexer {
  private val desc = LexicalDesc.plain.copy(
    spaceDesc = SpaceDesc.plain.copy(
      lineCommentStart = "#"
    )
  )

  private val errorConfig = new ErrorConfig {
  }

  private val lexer = Lexer(desc, errorConfig)

  /** Helper function to expose the fully method of the lexer.
    * @param p
    *   The parser to apply.
    * @return
    *   The resulting parser.
    */
  def fully[A](p: Parsley[A]): Parsley[A] = lexer.fully(p)
}