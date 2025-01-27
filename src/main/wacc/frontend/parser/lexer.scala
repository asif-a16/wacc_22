package wacc.frontend.parser

import parsley.Parsley
import parsley.token.{Lexer, Basic, Unicode}
import parsley.token.descriptions.*

object lexer {

  private def isValidChar(char: Int) = char >= ' ' && char != '\'' && char != '\"' && char != '\\'

  private val desc = LexicalDesc.plain.copy(
    nameDesc = NameDesc.plain.copy(
      identifierStart = Basic(c => c.isLetter || c == '_'),
      identifierLetter = Basic(c => c.isLetterOrDigit || c == '_')
    ),
    spaceDesc = SpaceDesc.plain.copy(
      lineCommentStart = "#"
    ),
    symbolDesc = SymbolDesc.plain.copy(
      hardOperators = Set(
        "!",
        "-",
        "len",
        "ord",
        "chr",
        "*",
        "%",
        "/",
        "+", //  "-", this symbol has two meanings
        ">",
        ">=",
        "<",
        "<=",
        "==",
        "!=",
        "&&",
        "||"
      ),
      hardKeywords = Set(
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
        "pair"
      )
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
      graphicCharacter = Unicode(isValidChar)
    )
  )
  private val lexer = Lexer(desc)
  val integer = lexer.lexeme.integer.decimal32

  val char = lexer.lexeme.character.ascii
  val string = lexer.lexeme.string.ascii
  val ident: Parsley[String] = lexer.lexeme.names.identifier
  val implicits = lexer.lexeme.symbol.implicits
  def fully[A](p: Parsley[A]): Parsley[A] = lexer.fully(p)
}
