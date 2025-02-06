package wacc

import parsley.{Parsley, Result}
import lexer.{ident, fully, intLiter, boolLiter, charLiter, strLiter, pairLiter}
import parsley.expr.{precedence, Ops, Prefix, InfixL, InfixN, InfixR, chain}
import parsley.Parsley.{some, many, pure}
import parsley.combinator.{sepBy, sepBy1}
import parsley.errors.ErrorBuilder
import lexer.implicits.implicitSymbol
import parsley.Parsley.atomic

object parser {
    implicit val eb: ErrorBuilder[WACCError] = new WACCErrorBuilder
    def parse(input: String): Result[WACCError, Stmt] = parser.parse[WACCError](input)

    lazy val parser = fully(program)

    lazy val program: Parsley[Stmt] =
        // println("--PROGRAM--")
        ("begin" ~> many(func) <~> stmt <~ "end").map { 
            case (fs, s) => fs.foldRight(s)(Sequence.apply) 
        }

    lazy val func: Parsley[Stmt] = 
        {
        // println("Entered Function")
        val paramList = 
            atomic("(" ~> sepBy(param, ",") <~ ")")
        
        atomic(Function(
            typeExpr, 
            ident,
            paramList,
            ("is" ~> stmt),
            // .explain("Function body must be preceded by 'is'")
            (returnStmt <~ "end")
            // .explain("Function must end with 'end'")
        ))
    } 
        // atomic(Function(
        //     typeExpr, 
        //     ident, 
        //     "(" ~> option(paramList) <~ ")", 
        //     ("is" ~> stmt), 
        //     returnStmt <~ "end"
        // ))

    // lazy val paramList = 
    //     println("-- Param List")
    //     ParamList(sepBy(param, ","))          // SepBy1 i think??? - Tanish


    lazy val param =
        // println("Entered param") 
        Param(typeExpr, ident)
        
    lazy val basicStmt: Parsley[Stmt] = 
        // println("Entered basicStmt")
        "skip".map(_ => Skip()) // Want to remove those brackets, jamie showed how to somewhere iirc - Tanish                quack quack you found a secret ducc :0 Congrats!
        | atomic(Create(typeExpr, ident <~ "=", rvalue))
        | Assign(lvalue <~ "=", rvalue)
        | Read("read" ~> lvalue)
        | Free("free" ~> expr) 
        | Return("return" ~> expr)
        | Exit("exit" ~> expr) 
        | Print("print" ~> expr)
        | Println("println" ~> expr)
    lazy val ifStmt: Parsley[Stmt] = 
        If("if" ~> expr, "then" ~> stmt, "else" ~> stmt <~ "fi")
    lazy val whileStmt: Parsley[Stmt] = 
        While("while" ~> expr, "do" ~> stmt <~ "done")
    lazy val blockStmt: Parsley[Stmt] = 
        Block("begin" ~> stmt <~ "end")
    // A single statement without sequences
    lazy val singleStmt: Parsley[Stmt] =
        // println("Entered singleStmt")
        basicStmt 
        | ifStmt 
        | whileStmt 
        | blockStmt
    // Handle sequences by parsing multiple statements separated by semicolons
    lazy val stmt: Parsley[Stmt] = 
        // println("Entered stmt")
        (singleStmt <~> many(";" ~> singleStmt)).map { case (first, rest) =>
            rest.foldLeft(first)(Sequence.apply)
        }
    
    lazy val returnStmt: Parsley[Stmt] =
        Return("return" ~> expr)
        | Exit("exit" ~> expr)
        | If("if" ~> expr, "then" ~> returnStmt, "else" ~> returnStmt <~ "fi")
    
    // EXPRESSIONS
    lazy val expr: Parsley[Expr] = precedence(
            atom
        ) (
        Ops(Prefix)(
            (Not from "!") 
            | (Neg from "-") 
            | (Len from "len") 
            | (Ord from "ord") 
            | (Chr from "chr")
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
        | arrayElem
        | Ident(ident) 
        | "(" ~> expr <~ ")"

    lazy val arrayElem: Parsley[ArrayElem] = 
        atomic(ArrayElem(ident, some("[" ~> expr <~ "]")))

    // TYPES
    lazy val typeExpr: Parsley[SynType] = 
        // println("Entered Type Expr")
        arrayType 
        | baseType 
        | pairType
    lazy val baseType: Parsley[SynType] = 
        "int".as(SynInt) 
        | "bool".as(SynBool) 
        | "char".as(SynChar) 
        | "string".as(SynString)

    lazy val arrayType: Parsley[SynType] =
        // atomic(
            chain.postfix(baseType | pairType)(("[" <~ "]").as(SynArray(_)))
        // )
    lazy val pairElemType: Parsley[SynType] = 
        "pair".as(SynPair(SynPairToken, SynPairToken))
        | arrayType 
        | baseType 

    lazy val pairType: Parsley[SynType] = 
        // atomic(
            SynPair(
                ("pair" ~> "(" ~> pairElemType), // First type parser
                ("," ~> pairElemType <~ ")")     // Second type parser
            )
        // )
    
    // STATEMENTS
    lazy val lvalue: Parsley[LValue] = 
        atomic(ArrayElemL(ident, some("[" ~> expr <~ "]")))
        | IdentL(ident) 
        | pairElem.map { case (fst, snd) => PairElem(fst, snd) }
    
    lazy val rvalue: Parsley[RValue] = 
        // println("Entered rvalue")
        ArrayLiterR(arrayLiter)
        | ExprR(expr)
        | ("newpair" ~> "(" ~> expr <~> "," ~> expr <~ ")").map { case (f, s) => NewPairR(f, s) } 
        | pairElem.map { case (fst, snd) => PairElem(fst, snd) } 
        | ("call" ~> ident <~> "(" ~> (argList | pure(Nil)) <~ ")").map { case (f, args) => CallR(f, args) }
    
    lazy val argList: Parsley[List[Expr]] = 
        sepBy1(expr, ",")           // SepBy1 i think??? - Tanish
    
    lazy val pairElem: Parsley[(String, LValue)] = 
        // println("Entered pairElem")
        ("fst" ~> lvalue).map("fst" -> _) 
        | ("snd" ~> lvalue).map("snd" -> _)

    lazy val arrayLiter: Parsley[List[Expr]] = 
        "[" ~> sepBy(expr, ",") <~ "]"
}
