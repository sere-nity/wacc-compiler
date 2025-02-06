package wacc

import parsley.{Parsley, Result}
import lexer.{ident, fully, intLiter, boolLiter, charLiter, strLiter, pairLiter}
import parsley.expr.{precedence, Ops, Prefix, InfixL, InfixN, InfixR}
import parsley.Parsley.{some, many, pure}
import parsley.combinator.{sepBy, sepBy1}
import parsley.errors.ErrorBuilder
import lexer.implicits.implicitSymbol
import parsley.Parsley.atomic
import parsley.errors.combinator.{fail, ErrorMethods}
import parsley.token.errors.Reason
import parsley.errors.DefaultErrorBuilder
import parsley.Parsley.lookAhead
import parsley.debug.DebugCombinators
import parsley.character.{satisfy, string}
import parsley.Parsley.notFollowedBy

object parser {
    implicit val eb: ErrorBuilder[WACCError] = new WACCErrorBuilder
    // was testing with the DefaultErrorBuilder but decided to use the WACCErrorBuilder
    // def parse[Err: ErrorBuilder](input: String): Result[Err, Stmt] = parser.parse(input)
    def parse(input: String): Result[WACCError, Stmt] = parser.parse[WACCError](input)

    lazy val parser = fully(program)

    // TODO - this explanation message is too generic
    // it uses this explanation everytime the entire program
    // fails to parse - we need to make it more specific
    lazy val program: Parsley[Stmt] =
        ("begin".explain("Program must start with begin") 
          ~> many(func) <~> stmt
          <~ "end".explain("Program must end with 'end'")).map { 
            case (fs, s) => fs.foldRight(s)(Sequence.apply) 
        }
 

    lazy val func: Parsley[Stmt] = {
        val emptyParams = pure(None)
        val nonEmptyParams = sepBy1(param, ",").map(ps => Some(ParamList(ps)))
        val paramList = "(" ~> (nonEmptyParams | emptyParams) <~ ")"
        
        
        atomic(Function(
            typeExpr, 
            ident,
            paramList,
            ("is" ~> stmt).explain("Function body must be preceded by 'is'"),
            (returnStmt <~ "end").explain("Function must end with 'end'"))
        )
    }
    
    

    lazy val param = 
        Param(typeExpr, ident)



    lazy val basicStmt: Parsley[Stmt] =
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
        basicStmt |
        ifStmt |
        whileStmt |
        blockStmt
    // Handle sequences by parsing multiple statements separated by semicolons
    lazy val stmt: Parsley[Stmt] = 
        (singleStmt <~> many(";" ~> singleStmt)).map { case (first, rest) =>
            rest.foldLeft(first)(Sequence.apply)
        }
    
    lazy val returnStmt: Parsley[Stmt] =
        Return("return" ~> expr)
        | Exit("exit" ~> expr)
        | If("if" ~> expr, "then" ~> returnStmt, "else" ~> returnStmt <~ "fi")
    
    // EXPRESSIONS
    lazy val expr: Parsley[Expr] = precedence(atom) (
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
        | Ident(ident.filterNot(_.endsWith("()"))) | 
            fail("Function calls are not allowed in expressions") 
        | "(" ~> expr <~ ")"

    lazy val arrayElem: Parsley[ArrayElem] = 
        atomic(ArrayElem(ident, some("[" ~> expr <~ "]")))

    // TYPES
    lazy val typeExpr: Parsley[SynType] = 
        (arrayType 
        | baseType 
        | pairType ).explain("Type must be 'int', 'bool', 'char', 'string', 'pair', or an array of one of these types")
    lazy val baseType: Parsley[SynType] =
      "int".as(SynInt)
    |  "bool".as(SynBool)
    |  "char".as(SynChar)
    |  "string".as(SynString)

    lazy val arrayType: Parsley[SynType] =
        // This is wrong need to change to exprType and fix infinite loop
        SynArray(atomic(baseType <~ "[") <~ "]")
    lazy val pairElemType: Parsley[SynType] = 
        baseType 
        | arrayType 
        | "pair".as(SynPair(SynPairToken, SynPairToken))

    lazy val pairType: Parsley[SynType] = 
        SynPair(
            ("pair" ~> "(" ~> pairElemType), // First type parser
            ("," ~> pairElemType <~ ")")            // Second type parser
    )

    
    // STATEMENTS
    lazy val lvalue: Parsley[LValue] = 
        atomic(ArrayElemL(ident, some("[" ~> expr <~ "]")))| 
        IdentL(
            ident.flatMap(id => 
            notFollowedBy("(").map(_ => id) <|> 
                fail(s"Invalid function call '$id': function declarations require separate return type and function name")
             )
        )
        | pairElem.map { case (fst, snd) => PairElem(fst, snd) }
    
    lazy val rvalue: Parsley[RValue] = 
        (ArrayLiterR(arrayLiter) <~ notFollowedBy("++").explain("Array concatenation operator '++' not supported in WACC")) 
        | ExprR(expr)
        | ("newpair" ~> "(" ~> expr <~> "," ~> expr <~ ")").map { case (f, s) => NewPairR(f, s) } 
        | pairElem.map { case (fst, snd) => PairElem(fst, snd) } 
        | ("call" ~> ident <~> "(" ~> (argList | pure(Nil)) <~ ")").map { case (f, args) => CallR(f, args) }
    
    lazy val argList: Parsley[List[Expr]] = 
        sepBy1(expr, ",")           // SepBy1 i think??? - Tanish
    
    lazy val pairElem: Parsley[(String, LValue)] = 
        ("fst" ~> lvalue).map("fst" -> _) 
        | ("snd" ~> lvalue).map("snd" -> _)

    lazy val arrayLiter: Parsley[List[Expr]] = 
        "[" ~> sepBy(expr, ",") <~ "]"
}
