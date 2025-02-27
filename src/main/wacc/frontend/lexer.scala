package wacc

import parsley.Parsley
import parsley.token.{Lexer, Basic}
import parsley.token.descriptions.{LexicalDesc, NameDesc, SpaceDesc, SymbolDesc, NumericDesc, TextDesc}
import parsley.token.errors.*
import parsley.character.satisfy
import parsley.Parsley.many
import parsley.Parsley.atomic
import parsley.syntax.character.{charLift, stringLift}

object lexer {
    // -- DESCRIPTION CONFIGURATION --
    private val desc = LexicalDesc.plain.copy(
        nameDesc = NameDesc.plain.copy(
            // identifiers must start with letters or underscore
            identifierStart = Basic(c => c.isLetter || c == '_'),
            // identifiers can contain letters, digits, or underscores
            identifierLetter = Basic(c => c.isLetterOrDigit || c == '_'),
        ),
        spaceDesc = SpaceDesc.plain.copy(
            // single-line comments start with "#"
            lineCommentStart = "#",
            // ignore whitespace
            space = Basic(_.isWhitespace)
        ),
        symbolDesc = SymbolDesc.plain.copy(
            hardKeywords = Set(
                "true", "false", "null",
                "len", "ord", "chr",
                "int", "bool", "char", "string", "pair",
                "begin", "end", "is",
                "skip", "read", "free", "return", "exit", "print", "println",
                "if", "then", "else", "fi",
                "while", "do", "done",
                "newpair", "call", "fst", "snd",
            ),
            hardOperators = Set(
                // Arithmetic operators
                "+", "-", "*", "/", "%",    
                // Comparison operators
                ">", ">=", "<", "<=", "==", "!=",   
                // Logical operators
                "&&", "||", "!",   
                // Assignment and structure
                "=",
                ";",
                ",",
                "[", "]",
                "(", ")"
            )            
        ),
        numericDesc = NumericDesc.plain,
        textDesc = TextDesc.plain
    )



    // --- ERROR CONFIGURATION ----  
    private val errConfig = new ErrorConfig {
        // Group binary operators by type
        private val binaryOperatorLabels = Map(
            Set("+", "-", "*", "/", "%") -> "arithmetic operator",
            Set(">", ">=", "<", "<=") -> "comparison operator",
            Set("==", "!=") -> "equality operator",
            Set("&&", "||") -> "logical operator"
        )

        override def labelSymbol: Map[String, LabelWithExplainConfig] = {
            // Flatten binary operators
            val binaryMappings = binaryOperatorLabels.flatMap { case (ops, label) =>
                ops.map(_ -> Label(label))
            }
            // Combine all mappings
            binaryMappings ++ Map(
                "=" -> Label("assignment operator"),
                ";" -> Label("statement separator"),
                "(" -> Label("opening parenthesis"),
                ")" -> LabelAndReason("expected closing bracket", "closing parenthesis"),
                "[" -> Label("opening square bracket"),
                "]" -> Label("closing square bracket")
            )
        }

        // TODO: override number labels 
        def pos(line: Int, col: Int) = 
            s"at line $line, column $col"
    }

    val lexer = Lexer(desc, errConfig)


    val implicits = lexer.lexeme.symbol.implicits
    def fully[A](p: Parsley[A]): Parsley[A] = lexer.fully(p)
    // --- TOKEN PARSERS --- 

    // LEXICAL STRUCTURE
    val intLiter = lexer.lexeme.integer.decimal32
    val intL = lexer.lexeme.integer.decimal
    val boolLiter: Parsley[Boolean] = lexer.lexeme(
        atomic("true" | "false").map {
            case "true" => true
            case "false" => false
        }
    )
    val charLiter: Parsley[Char] = lexer.lexeme(atomic("'" ~> character <~ "'"))
    val strLiter: Parsley[String] = lexer.lexeme(atomic('"' ~> many(character) <~ '"')).map(chars => chars.flatMap(c => reverseEscape.getOrElse(c, c.toString)).mkString)
    val character: Parsley[Char] =
        satisfy(
            c => c >= ' ' && c <= '~' // Graphic ASCII char
            && c != '\\' && c != '\'' && c != '"' // Exceptions
        ) |
        atomic('\\' ~> escapedChar) // Escaped character
    val escapedChar: Parsley[Char] =
        satisfy(c => escapeMappings.contains(c)).map(c => escapeMappings(c).toChar)
    val escapeMappings = Map(
        '0' -> 0x00,   
        'b' -> 0x08,  
        't' -> 0x09,
        'n' -> 0x0A,  
        'f' -> 0x0C,  
        'r' -> 0x0D,
        '"' -> 0x22,
        '\'' -> 0x27,
        '\\' -> 0x5C  
    )
    val reverseEscape = escapeMappings.map {case (k, v) => (v.toChar, s"\\$k")}  + (('"', "\\\""))
    val pairLiter: Parsley[String] = lexer.lexeme(atomic("null"))
    val ident: Parsley[String] = lexer.lexeme.names.identifier
}

