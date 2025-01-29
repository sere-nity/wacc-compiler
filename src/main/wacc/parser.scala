package wacc

import parsley.{Parsley, Result}

// XXX make this import more specific!
import lexer._


// Make all the lazy vals private?? - Tanish

// import parsley.token.{Lexer, Basic}
// import parsley.token.descriptions.{LexicalDesc, NameDesc, SpaceDesc, SymbolDesc, NumericDesc, TextDesc}
// import parsley.token.errors.ErrorConfig
// import parsley.character.satisfy
import parsley.expr.{precedence, Ops, Prefix, InfixL, InfixN, InfixR }
//, chain}
import parsley.Parsley.{some, many, pure}
// empty, 
import parsley.syntax.character.{stringLift}
// charLift,
import parsley.combinator.sepBy
// import parsley.Parsley.eof
import parsley.errors.ErrorBuilder

object parser {
    implicit val eb: ErrorBuilder[WACCError] = new WACCErrorBuilder
    def parse(input: String): Result[WACCError, Stmt] = parser.parse[WACCError](input)

    // EXPRESSIONS
    lazy val expr: Parsley[Expr] = precedence(atom) (
        Ops(Prefix)(
            (Not from "!") |
            (Neg from "-") |
            (Len from "len") |
            (Ord from "ord") |
            (Chr from "chr")
        ),
        Ops(InfixL)(
            (Mul from "*") | (Div from "/" ) | (Mod from "%")
        ),
        Ops(InfixL)(
            (Add from "+") | (Sub from "-")
        ),
        Ops(InfixN)(
            (GT from ">") | (GTE from ">=") |
            (LT from "<") | (LTE from "<=")
        ),
        Ops(InfixN)(
            (EQ from "==") | (NEQ from "!=")
        ),
        Ops(InfixR)(
            (And from "&&" )
        ),
        Ops(InfixR)(
            (Or from "||")
        )
    )
    lazy val atom: Parsley[Expr] = 
        IntLiter(intLiter) 
        | BoolLiter(boolLiter) 
        | CharLiter(charLiter) 
        | StrLiter(strLiter) 
        | PairLiter(pairLiter) 
        | Ident(ident) 
        | arrayElem 
        | "(" ~> expr <~ ")"

    lazy val arrayElem: Parsley[ArrayElem] = 
        ArrayElem(ident, some("[" ~> expr <~ "]"))

    // TYPES
    lazy val typeExpr: Parsley[SynType] = 
        baseType 
        | arrayType 
        | pairType
    
    lazy val baseType: Parsley[SynType] = 
        "int".as(SynInt) 
        | "bool".as(SynBool) 
        | "char".as(SynChar) 
        | "string".as(SynString)
    
    lazy val arrayType: Parsley[SynType] = 
        SynArray(typeExpr <~ "[]")

    lazy val pairElemType: Parsley[SynType] = 
        baseType 
        | arrayType 
        | "pair".as(SynPair(SynPairToken, SynPairToken))  

    lazy val pairType: Parsley[SynType] = SynPair(
        ("pair" ~> "(" ~> pairElemType), // First type parser
        (pairElemType <~ ")")            // Second type parser
    )
    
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
    
    lazy val paramList: Parsley[List[(SynType, String)]] = 
        sepBy(param, ",")
    
    lazy val param: Parsley[(SynType, String)] = 
        typeExpr <~> ident
    
    lazy val stmt: Parsley[Stmt] = 
    "skip".map(_ => Skip()) // Want to remove those brackets, jamie showed how to somewhere iirc - Tanish                quack quack you found a secret ducc :0 Congrats!
        | (typeExpr <~> ident <~ "=" <~> rvalue).map { case ((t, n), r) => Create(t, n, r) } 
        | (lvalue <~ "=" <~> rvalue).map { case (l, r) => Assign(l, r) } 
        | Read("read" ~> lvalue)
        | Free("free" ~> expr) 
        | Return("return" ~> expr)
        | Exit("exit" ~> expr) 
        | Print("print" ~> expr)
        | Println("println" ~> expr)
        // Theres an infinite loop somewhere below this I think??? its weird -- Tanish
        // | ("if" ~> expr <~> "then" ~> stmt <~> "else" ~> stmt <~ "fi").map { case ((c, t), e) => If(c, t, e) } 
        // | ("while" ~> expr <~> "do" ~> stmt <~ "done").map { case (c, b) => While(c, b) } 
        // | Block("begin" ~> stmt <~ "end")
        // | (stmt <~ ";" <~> stmt).map { case (s1, s2) => Sequence(s1, s2) }
    
    lazy val lvalue: Parsley[LValue] = 
        IdentL(ident) 
        | arrayElem.map(a => ArrayElemL(a.ident, a.indices)) 
        | pairElem.map { case (fst, snd) => PairElem(fst, snd) }
    
    lazy val rvalue: Parsley[RValue] = 
        ExprR(expr)
        | ArrayLiterR(arrayLiter)
        | ("newpair" ~> "(" ~> expr <~> "," ~> expr <~ ")").map { case (f, s) => NewPairR(f, s) } 
        | pairElem.map { case (fst, snd) => PairElem(fst, snd) } 
        | ("call" ~> ident <~> "(" ~> (argList | pure(Nil)) <~ ")").map { case (f, args) => CallR(f, args) }
    
    lazy val argList: Parsley[List[Expr]] = 
        sepBy(expr, ",")
    
    lazy val pairElem: Parsley[(String, LValue)] = 
        ("fst" ~> lvalue).map("fst" -> _) 
        | ("snd" ~> lvalue).map("snd" -> _)

    lazy val arrayLiter: Parsley[List[Expr]] = 
        "[" ~> (sepBy(expr, ",") | pure(Nil)) <~ "]" // Nil used as fallback

    private lazy val parser = fully(program)
}
