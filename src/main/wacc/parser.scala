package wacc

import parsley.{Parsley, Result}
import lexer.{ident, fully, intLiter, boolLiter, charLiter, strLiter, pairLiter}
import parsley.expr.{precedence, Ops, Prefix, InfixL, InfixN, InfixR}
import parsley.Parsley.{some, many, pure}
import parsley.syntax.character.stringLift
import parsley.combinator.sepBy
import parsley.errors.ErrorBuilder

object parser {
    implicit val eb: ErrorBuilder[WACCError] = new WACCErrorBuilder
    def parse(input: String): Result[WACCError, Stmt] = parser.parse[WACCError](input)

    // EXPRESSIONS
    lazy val expr: Parsley[Expr] = precedence(atom)(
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
        intLiter.map(IntLiter.apply) | 
        boolLiter.map(BoolLiter.apply) | 
        charLiter.map(CharLiter.apply) | 
        strLiter.map(StrLiter.apply) | 
        pairLiter.map(PairLiter.apply) | 
        ident.map(Ident.apply) | 
        arrayElem | 
        ("(" ~> expr <~ ")") 


    lazy val arrayElem: Parsley[ArrayElem] = 
        (ident <~> some("[" ~> expr <~ "]")).map(ArrayElem.apply)

    // TYPES
    lazy val typeExpr: Parsley[SynType] = 
        baseType |
        arrayType |
        pairType
    lazy val baseType: Parsley[SynType] = 
        "int".as(SynInt) | 
        "bool".as(SynBool) | 
        "char".as(SynChar) | 
        "string".as(SynString)
    lazy val arrayType: Parsley[SynType] = {
        lazy val arrayDims: SynType => Parsley[SynType] = t =>
            ("[]" ~> arrayDims(SynArray(t))) | pure(t)
        baseType.flatMap(arrayDims)
    }
    lazy val pairElemType: Parsley[SynType] = 
        baseType |
        arrayType |
        "pair".as(SynPair(SynPairToken, SynPairToken))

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
    lazy val paramList: Parsley[List[(SynType, String)]] = sepBy(param, ",")
    lazy val param: Parsley[(SynType, String)] = typeExpr <~> ident
    lazy val basicStmt: Parsley[Stmt] = 
        "skip".map(_ => Skip()) | 
        (typeExpr <~> ident <~ "=" <~> rvalue).map { case ((t, n), r) => Create(t, n, r) } |
        (lvalue <~ "=" <~> rvalue).map { case (l, r) => Assign(l, r) } |
        ("read" ~> lvalue).map(Read.apply) |
        ("free" ~> expr).map(Free.apply) |
        ("return" ~> expr).map(Return.apply) |
        ("exit" ~> expr).map(Exit.apply) |
        ("print" ~> expr).map(Print.apply) |
        ("println" ~> expr).map(Println.apply)
    lazy val ifStmt: Parsley[Stmt] = ("if" ~> expr <~> "then" ~> stmt <~> "else" ~> stmt <~ "fi").map { case ((c, t), e) => If(c, t, e) }
    lazy val whileStmt: Parsley[Stmt] = ("while" ~> expr <~> "do" ~> stmt <~ "done").map { case (c, b) => While(c, b) }
    lazy val blockStmt: Parsley[Stmt] = ("begin" ~> stmt <~ "end").map(Block.apply)
    // A single statement without sequences
    lazy val singleStmt: Parsley[Stmt] =
        basicStmt |
        ifStmt |
        whileStmt |
        blockStmt
    // Handle sequences by parsing multiple statements separated by semicolons
    lazy val stmt: Parsley[Stmt] = 
        (singleStmt <~> many(";" ~> singleStmt)).map { case (first, rest) =>
            rest.foldLeft(first)(Sequence.apply)
        }
    lazy val lvalue: Parsley[LValue] = 
        ident.map(IdentL.apply) | 
        arrayElem.map(a => ArrayElemL(a.ident, a.indices)) | 
        pairElem.map { case (fst, snd) => PairElem(fst, snd) }
    lazy val rvalue: Parsley[RValue] = 
        expr.map(ExprR.apply) |
        arrayLiter.map(ArrayLiterR.apply) |
        ("newpair" ~> "(" ~> expr <~> "," ~> expr <~ ")").map { case (f, s) => NewPairR(f, s) } |
        pairElem.map { case (fst, snd) => PairElem(fst, snd) } |
        ("call" ~> ident <~> "(" ~> (argList | pure(Nil)) <~ ")").map { case (f, args) => CallR(f, args) }
    lazy val argList: Parsley[List[Expr]] = sepBy(expr, ",")
    lazy val pairElem: Parsley[(String, LValue)] = 
        ("fst" ~> lvalue).map("fst" -> _) | 
        ("snd" ~> lvalue).map("snd" -> _)
    lazy val arrayLiter: Parsley[List[Expr]] = "[" ~> (sepBy(expr, ",") | pure(Nil)) <~ "]" // Nil used as fallback

    lazy val parser = fully(program)
}
