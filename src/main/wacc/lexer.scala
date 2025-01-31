package wacc

import parsley.Parsley
import parsley.token.{Lexer, Basic}
import parsley.token.descriptions.{LexicalDesc, NameDesc, SpaceDesc, SymbolDesc, NumericDesc, TextDesc}
import parsley.token.errors.*
import parsley.character.satisfy
import parsley.Parsley.many
import parsley.syntax.character.{charLift, stringLift}
// import parsley.combinator.sepBy
import parsley.Parsley.eof

final val INT32_MIN = -2147483648 // -2^31
final val INT32_MAX = 2147483647  // 2^31 - 1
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
            
            // I dont think we need multi-line comments?? - Tanish
            // multi-line comments start with "/*" and end with "*/"
            // multiLineCommentStart = "/*",
            // multiLineCommentEnd = "*/",
            // ignore whitespace
            space = Basic(_.isWhitespace)
        ),
        symbolDesc = SymbolDesc.plain.copy(
            hardKeywords = Set(
                "true", "false", "null",
                "len", "ord", "chr", // TODO: should these unary operators be hard keywords?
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

        // override number labels TODO
        def pos(line: Int, col: Int) = 
            s"at line $line, column $col"
    }

    private val lexer = Lexer(desc, errConfig)

    val implicits = lexer.lexeme.symbol.implicits
    def fully[A](p: Parsley[A]): Parsley[A] = lexer.fully(p)

    // --- TOKEN PARSERS --- 

    // LEXICAL STRUCTURE
    val intLiter = lexer.lexeme.integer.decimal32
    val boolLiter: Parsley[Boolean] = lexer.lexeme("true".as(true) | "false".as(false))
    val charLiter: Parsley[Char] = lexer.lexeme("'" ~> char <~ "'")
    val strLiter: Parsley[String] = lexer.lexeme('"' ~> many(char) <~ '"').map(_.mkString)
    // val charLiter = lexer.lexeme.character.ascii
    // val strLiter = lexer.lexeme.string.ascii
    // There must be a better way to define this (see charLiter above) - Tanish
    val char: Parsley[Char] =
        satisfy(
            c => c >= ' ' && c <= '~' // Graphic ASCII char
            && c != '\\' && c != '\'' && c != '"' // Exceptions
        ) |
        ('\\' ~> escapedChar) // Escaped character
    val escapedChar: Parsley[Char] =
        satisfy(c => c == '0' || c == 'b' || c == 't' || c == 'n' || c == 'f' || c == 'r' || c == '"' || c == '\'' || c == '\\')
    // Doesnt this need to be made lexeme, ie lexer.lexeme(atomic("null"))
    val pairLiter: Parsley[String] = lexer.lexeme("null")
    val ident: Parsley[String] = lexer.lexeme.names.identifier
}

