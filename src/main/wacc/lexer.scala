package wacc

import parsley.Parsley
import parsley.token.{Lexer, Basic}
import parsley.token.descriptions.*

object lexer {
    private val desc = LexicalDesc.plain.copy(
        nameDesc = NameDesc.plain.copy(
            identifierStart = Basic(c => c.isLetter || c == '_'),
            identifierLetter = Basic(c => c.isLetterOrDigit || c == '_'),
        ),
        spaceDesc = SpaceDesc.plain,
        symbolDesc = SymbolDesc.plain.copy(
            hardOperators = Set("!","-","len","ord","chr",
                                "*","%","/",
                                "+", //  "-", this symbol has two meanings
                                ">",">=","<","<=",
                                "==","!=",
                                "&&",
                                "||"),
        )
    )
    private val lexer = Lexer(desc)

    val integer = lexer.lexeme.integer.decimal

    // TODO: Exclude disallowed characters
    val char = lexer.lexeme.character.ascii
    val string = lexer.lexeme.string.ascii
    val ident: Parsley[String] = lexer.lexeme.names.identifier
    val implicits = lexer.lexeme.symbol.implicits
    def fully[A](p: Parsley[A]): Parsley[A] = lexer.fully(p)
}
