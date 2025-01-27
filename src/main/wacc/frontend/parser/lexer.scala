package wacc.frontend.parser

import parsley.Parsley
import parsley.token.{Lexer, Basic, Unicode}
import parsley.token.descriptions.*

object lexer {

  // Function used to exclude invalid characters from the lexer
  private def isValidChar(char: Int) = char >= ' ' && char != '\'' && char != '\"' && char != '\\'

  private val desc = LexicalDesc.plain.copy(
    nameDesc = NameDesc.plain.copy(
      // Variable name must start with a letter or an underscore
      identifierStart = Basic(c => c.isLetter || c == '_'),
      // Variable name can contain letters, digits or underscores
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
        "+",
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
  private val lexer = Lexer(desc)

  // Integers are 32 bit signed integers
  val integer = lexer.lexeme.integer.decimal32

  // Any ASCII character, applying the isValidChar function
  val char = lexer.lexeme.character.ascii

  // A string of ASCII characters, applying the isValidChar function
  val string = lexer.lexeme.string.ascii

  // Variable names
  val ident = lexer.lexeme.names.identifier

  // Implicit symbols
  val implicits = lexer.lexeme.symbol.implicits

  // Helper function to expose the fully method of the lexer
  def fully[A](p: Parsley[A]): Parsley[A] = lexer.fully(p)
}
