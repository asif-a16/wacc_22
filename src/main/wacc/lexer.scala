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
        spaceDesc = SpaceDesc.plain.copy(
            lineCommentStart = "#",
        ),
        symbolDesc = SymbolDesc.plain.copy(
            hardOperators = Set("!","-","len","ord","chr",
                                "*","%","/",
                                "+", //  "-", this symbol has two meanings
                                ">",">=","<","<=",
                                "==","!=",
                                "&&",
                                "||"),
            hardKeywords = Set("begin","end","skip","read","free","return","exit","print","println","if","then","else","fi","while","do","done","newpair","call", "fst", "snd"),
        ),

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
