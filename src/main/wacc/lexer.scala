package wacc

import parsley.Parsley
import parsley.token.{Lexer, Basic}
import parsley.token.descriptions.{LexicalDesc, NameDesc, SpaceDesc, SymbolDesc, NumericDesc, TextDesc}
import parsley.token.errors.*
import parsley.character.satisfy
import parsley.expr.{precedence, Ops, Prefix, InfixL, InfixN, InfixR}
import parsley.Parsley.{some, many, empty, pure}
import parsley.syntax.character.{charLift, stringLift}
import parsley.combinator.sepBy
import parsley.Parsley.eof

final val INT32_MIN = -2 ^ 31
final val INT32_MAX = 2 ^ 31 - 1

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
            // TODO: whitespace between tokens
            // single-line comments start with "#"
            lineCommentStart = "#",
            // multi-line comments start with "/*" and end with "*/"
            multiLineCommentStart = "/*",
            multiLineCommentEnd = "*/",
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

    // TODO: unused so can we remove? Or why do we need these?
    val integer = lexer.lexeme.integer.decimal
    val implicits = lexer.lexeme.symbol.implicits

    def fully[A](p: Parsley[A]): Parsley[A] = lexer.fully(p)

    // --- TOKEN PARSERS --- 

    // TODO: HI BOWEN AND TANISH! (I think we need to move some of this stuff to the parser.scala file) - Serene
    // LEXICAL STRUCTURE
    val intLiter: Parsley[BigInt] = 
        (intSign.map {
            case '-' => BigInt(-1) 
            case '+' => BigInt(1)  
        } <~> some(digit)).flatMap { 
            case (sign, digits) => 
                val value = sign * BigInt(digits.mkString)
                if (value >= INT32_MIN && value <= INT32_MAX) pure(value)
                else empty.map(_ => value) // Fail parsing if out of int32 range
        }
    val digit: Parsley[Char] = satisfy(c => c >= '0' && c <= '9')
    val intSign: Parsley[Char] = satisfy(c => c == '+' || c == '-')
    val boolLiter: Parsley[Boolean] = "true".map(_ => true) | "false".map(_ => false)
    val charLiter: Parsley[Char] = "'" ~> char <~ "'"
    val strLiter: Parsley[String] = ('"' ~> many(char) <~ '"').map(_.mkString)
    val char: Parsley[Char] = 
        satisfy(
            c => c >= ' ' && c <= '~' // Graphic ASCII char
            && c != '\\' && c != '\'' && c != '"' // Exceptions
        ) |
        ('\\' ~> escapedChar) // Escaped character
    val escapedChar: Parsley[Char] =
        satisfy(c => c == '0' || c == 'b' || c == 't' || c == 'n' || c == 'f' || c == 'r' || c == '"' || c == '\'' || c == '\\')
    val pairLiter: Parsley[String] = "null"
    val ident: Parsley[String] = lexer.lexeme.names.identifier
    val comment: Parsley[Unit] = ('#' ~> many(satisfy(c => c != '\n')) ~> ('\n' | eof)).void // No return val as can ignore comments

    // EXPRESSIONS
    lazy val expr: Parsley[Expr] = precedence(atom)(
        Ops(Prefix)(unaryOp.map(op => (x: Expr) => UnaryOp(op, x))),
        Ops(InfixL)(("*" | "%" | "/").map(op => (l: Expr, r: Expr) => BinaryOp(l, op, r))),
        Ops(InfixL)(("+" | "-").map(op => (l: Expr, r: Expr) => BinaryOp(l, op, r))),
        Ops(InfixN)((">" | ">=" | "<" | "<=").map(op => (l: Expr, r: Expr) => BinaryOp(l, op, r))),
        Ops(InfixN)(("==" | "!=").map(op => (l: Expr, r: Expr) => BinaryOp(l, op, r))),
        Ops(InfixR)("&&".map(op => (l: Expr, r: Expr) => BinaryOp(l, op, r))),
        Ops(InfixR)("||".map(op => (l: Expr, r: Expr) => BinaryOp(l, op, r)))
    )
    lazy val atom: Parsley[Expr] = 
        intLiter.map(IntLiter.apply) | 
        boolLiter.map(BoolLiter.apply) | 
        charLiter.map(CharLiter.apply) | 
        strLiter.map(StrLiter.apply) | 
        pairLiter.map(PairLiter.apply) | 
        ident.map(Ident.apply) | 
        arrayElem | 
        ("(" ~> expr <~ ")")
    val unaryOp: Parsley[String] = "!" | "-" | "len" | "ord" | "chr"
    val binaryOp: Parsley[String] = "*" | "/" | "%" | "+" | "-" | ">" | ">=" | "<" | "<=" | "==" | "!=" | "&&" | "||"
    lazy val arrayElem: Parsley[ArrayElem] = 
        (ident <~> some("[" ~> expr <~ "]")).map(ArrayElem.apply)

    // TYPES
    lazy val typeExpr: Parsley[Type] = 
        baseType |
        arrayType |
        pairType
    val baseType: Parsley[Type] = 
        ("int" | "bool" | "char" | "string").map(BaseType.apply)
    val arrayType: Parsley[Type] = typeExpr <~ "[" <~ "]"
    val pairType: Parsley[Type] = "pair" ~> "(" ~> pairElemType <~ "," ~> pairElemType <~ ")"
    val pairElemType: Parsley[Type] = baseType | arrayType | "pair".map(BaseType.apply)

    // STATEMENTS
    lazy val program: Parsley[Stmt] = 
        ("begin" ~> many(func) <~> stmt <~ "end").map { case (fs, s) => fs.foldRight(s)(Sequence.apply) }
    lazy val func: Parsley[Stmt] = 
        typeExpr.flatMap { retType =>
            ident.flatMap { name =>
                ("(" ~> paramList <~ ")").flatMap { params =>
                    ("is" ~> stmt <~ "end").map { body =>
                        Function(retType, name, params.map(_._2), body)
                    }
                }
            }
        }
    val paramList: Parsley[List[(Type, String)]] = sepBy(param, ",")
    val param: Parsley[(Type, String)] = typeExpr <~> ident
    val stmt: Parsley[Stmt] = 
        "skip".map(_ => Skip()) | 
        (typeExpr <~> ident <~ "=" <~> rvalue).map { case ((t, n), r) => Create(t, n, r) } |
        (lvalue <~ "=" <~> rvalue).map { case (l, r) => Assign(l, r) } |
        ("read" ~> lvalue).map(Read.apply) |
        ("free" ~> expr).map(Free.apply) |
        ("return" ~> expr).map(Return.apply) |
        ("exit" ~> expr).map(Exit.apply) |
        ("print" ~> expr).map(Print.apply) |
        ("println" ~> expr).map(Println.apply) |
        ("if" ~> expr <~> "then" ~> stmt <~> "else" ~> stmt <~ "fi").map { case ((c, t), e) => If(c, t, e) } |
        ("while" ~> expr <~> "do" ~> stmt <~ "done").map { case (c, b) => While(c, b) } |
        ("begin" ~> stmt <~ "end").map(Block.apply) |
        (stmt <~ ";" <~> stmt).map { case (s1, s2) => Sequence(s1, s2) }
    val lvalue: Parsley[LValue] = 
        ident.map(IdentL.apply) | 
        arrayElem.map(a => ArrayElemL(a.ident, a.indices)) | 
        pairElem.map { case (fst, snd) => PairElem(fst, snd) }
    val rvalue: Parsley[RValue] = 
        expr.map(ExprR.apply) |
        arrayLiter.map(ArrayLiterR.apply) |
        ("newpair" ~> "(" ~> expr <~> "," ~> expr <~ ")").map { case (f, s) => NewPairR(f, s) } |
        pairElem.map { case (fst, snd) => PairElem(fst, snd) } |
        ("call" ~> ident <~> "(" ~> (argList <|> pure(Nil)) <~ ")").map { case (f, args) => CallR(f, args) }
    val argList: Parsley[List[Expr]] = sepBy(expr, ",")
    val pairElem: Parsley[(String, LValue)] = 
        ("fst" ~> lvalue).map("fst" -> _) | 
        ("snd" ~> lvalue).map("snd" -> _)
    val arrayLiter: Parsley[List[Expr]] = "[" ~> (sepBy(expr, ",") <|> pure(Nil)) <~ "]" // Nil used as fallback
}

