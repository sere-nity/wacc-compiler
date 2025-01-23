package wacc

import parsley.{Parsley, Result}

// XXX make this import more specific!
import lexer._

import parsley.token.{Lexer, Basic}
import parsley.token.descriptions.{LexicalDesc, NameDesc, SpaceDesc, SymbolDesc, NumericDesc, TextDesc}
import parsley.token.errors.ErrorConfig
import parsley.character.satisfy
import parsley.expr.{precedence, Ops, Prefix, InfixL, InfixN, InfixR, chain}
import parsley.Parsley.{some, many, empty, pure}
import parsley.syntax.character.{charLift, stringLift}
import parsley.combinator.sepBy
import parsley.Parsley.eof

object parser {
    def parse(input: String): Result[String, Stmt] = parser.parse(input)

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
    lazy val unaryOp: Parsley[String] = "!" | "-" | "len" | "ord" | "chr"
    lazy val binaryOp: Parsley[String] = "*" | "/" | "%" | "+" | "-" | ">" | ">=" | "<" | "<=" | "==" | "!=" | "&&" | "||"
    lazy val arrayElem: Parsley[ArrayElem] = 
        (ident <~> some("[" ~> expr <~ "]")).map(ArrayElem.apply)

    // TYPES
    lazy val typeExpr: Parsley[Type] = 
        baseType |
        arrayType |
        pairType
    lazy val baseType: Parsley[Type] = 
        ("int" | "bool" | "char" | "string").map(BaseType.apply)
    lazy val arrayType: Parsley[Type] = typeExpr <~ "[" <~ "]"
    lazy val pairType: Parsley[Type] = "pair" ~> "(" ~> pairElemType <~ "," ~> pairElemType <~ ")"
    lazy val pairElemType: Parsley[Type] = baseType | arrayType | "pair".map(BaseType.apply)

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
    lazy val paramList: Parsley[List[(Type, String)]] = sepBy(param, ",")
    lazy val param: Parsley[(Type, String)] = typeExpr <~> ident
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
    lazy val lvalue: Parsley[LValue] = 
        ident.map(IdentL.apply) | 
        arrayElem.map(a => ArrayElemL(a.ident, a.indices)) | 
        pairElem.map { case (fst, snd) => PairElem(fst, snd) }
    lazy val rvalue: Parsley[RValue] = 
        expr.map(ExprR.apply) |
        arrayLiter.map(ArrayLiterR.apply) |
        ("newpair" ~> "(" ~> expr <~> "," ~> expr <~ ")").map { case (f, s) => NewPairR(f, s) } |
        pairElem.map { case (fst, snd) => PairElem(fst, snd) } |
        ("call" ~> ident <~> "(" ~> (argList <|> pure(Nil)) <~ ")").map { case (f, args) => CallR(f, args) }
    lazy val argList: Parsley[List[Expr]] = sepBy(expr, ",")
    lazy val pairElem: Parsley[(String, LValue)] = 
        ("fst" ~> lvalue).map("fst" -> _) | 
        ("snd" ~> lvalue).map("snd" -> _)
    lazy val arrayLiter: Parsley[List[Expr]] = "[" ~> (sepBy(expr, ",") <|> pure(Nil)) <~ "]" // Nil used as fallback

    private lazy val parser = fully(program)
}
