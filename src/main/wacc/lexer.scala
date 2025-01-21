package wacc


import parsley.Parsley
import parsley.token.{Lexer, Basic}
import parsley.token.descriptions.*
import parsley.token.errors.*


object lexer {

    // -- DESCRIPTION CONFIGURATION --
    private val desc = LexicalDesc.plain.copy(
        nameDesc = NameDesc.plain.copy(
            // identifiers must start with letters or underscore
            identifierStart = Basic(c => c.isLetter || c == '_'),
            // identifiers can contain letters, digits, or underscores
            identifierLetter = Basic(c => c.isLetterOrDigit || c == '_')
        ),
        spaceDesc = SpaceDesc.plain.copy(
            // whitespace between tokens
            // single-line comments start with "#"
            // multi-line comments start with "/*" and end with "*/"
        ),
        // TODO
        symbolDesc = SymbolDesc.plain,
        numericDesc = NumericDesc.plain,
        textDesc = TextDesc.plain
    )

    // --- ERROR CONFIGURATION ----  
    private val errConfig = new ErrorConfig {
            // TODO 

    }

    private val lexer = Lexer(desc, errConfig)

    val integer = lexer.lexeme.integer.decimal
    val implicits = lexer.lexeme.symbol.implicits
    def fully[A](p: Parsley[A]): Parsley[A] = lexer.fully(p)

    // --- TOKEN PARSERS --- 

    // LITERALS 
    val intLiter: Parsley[BigInt] = lexer.lexeme.signed.decimal
    // digit 
    // int-sign
    // bool-liter
    // char-liter
    // str-liter
    // ....

    // EXPRESSIONS

    // TYPES

    // STATEMENTS

    // ADDITIONAL SYNTACTIC REQUIREMENTS 

}
