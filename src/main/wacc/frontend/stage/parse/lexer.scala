package wacc.frontend

import parsley.Parsley
import parsley.token.{Lexer, Basic}
import parsley.token.descriptions.*

object lexer {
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
        literals = Set('\'', '\"', '\\'),
        mapping = Map(
          "0" -> 0x0000,
          "a" -> 0x0007,
          "b" -> 0x0008,
          "f" -> 0x000c,
          "n" -> 0x000a,
          "r" -> 0x000d,
          "t" -> 0x0009,
          "v" -> 0x000b,
          "NUL" -> 0x0000,
          "SOH" -> 0x0001,
          "STX" -> 0x0002,
          "ETX" -> 0x0003,
          "EOT" -> 0x0004,
          "ENQ" -> 0x0005,
          "ACK" -> 0x0006,
          "BEL" -> 0x0007,
          "BS" -> 0x0008,
          "HT" -> 0x0009,
          "LF" -> 0x000a,
          "VT" -> 0x000b,
          "FF" -> 0x000c,
          "CR" -> 0x000d,
          "SO" -> 0x000e,
          "SI" -> 0x000f,
          "DLE" -> 0x0010,
          "DC1" -> 0x0011,
          "DC2" -> 0x0012,
          "DC3" -> 0x0013,
          "DC4" -> 0x0014,
          "NAK" -> 0x0015,
          "SYN" -> 0x0016,
          "ETB" -> 0x0017,
          "CAN" -> 0x0018,
          "EM" -> 0x0019,
          "SUB" -> 0x001a,
          "ESC" -> 0x001b,
          "FS" -> 0x001c,
          "GS" -> 0x001d,
          "RS" -> 0x001e,
          "US" -> 0x001f,
          "SP" -> 0x0020,
          "DEL" -> 0x007f
        )
      )
    )
  )
  private val lexer = Lexer(desc)

  val integer = lexer.lexeme.integer.decimal32

  // TODO: Exclude disallowed characters
  val char = lexer.lexeme.character.ascii
  val string = lexer.lexeme.string.ascii
  val ident: Parsley[String] = lexer.lexeme.names.identifier
  val implicits = lexer.lexeme.symbol.implicits
  def fully[A](p: Parsley[A]): Parsley[A] = lexer.fully(p)
}
