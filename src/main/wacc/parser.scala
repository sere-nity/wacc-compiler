package wacc

import parsley.{Parsley, Result}
import lexer.{ident, fully, intLiter, boolLiter, charLiter, strLiter, pairLiter}
import parsley.expr.{precedence, Ops, Prefix, InfixL, InfixN, InfixR, chain}
import parsley.Parsley.{some, many, pure}
import parsley.combinator.{sepBy, sepBy1}
import parsley.errors.ErrorBuilder
import lexer.implicits.implicitSymbol
import parsley.Parsley.atomic
import parsley.errors.combinator.{fail, ErrorMethods}
import parsley.Parsley.notFollowedBy
import parsley.position.{pos}
import java.io.File

object parser {
    implicit val eb: ErrorBuilder[WACCError] = new WACCErrorBuilder
    // was testing with the DefaultErrorBuilder but decided to use the WACCErrorBuilder
    // def parse[Err: ErrorBuilder](input: String): Result[Err, Stmt] = parser.parse(input)
    def parse(input: String): Result[WACCError, Stmt] = parser.parse[WACCError](input)
    def parseFile(input: File) = parser.parseFile[WACCError](input)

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

    lazy val func: Parsley[Stmt] = 
        val param = Param(typeExpr, ident)
        val paramList = "(" ~> sepBy(param, ",") <~ ")"
        atomic(Function(
            typeExpr, 
            ident,
            paramList,
            "is" ~> stmt.flatMap(failIfNotReturning) <~ "end"
        ))

    
    // def failIfNotReturning(stmt: Stmt): Parsley[(Option[Stmt], Stmt)] = stmt match {
    //     case Sequence(init, last) => failIfNotReturning(last).as((Some(init), last));
    //     case Return(_, _) | Exit(_, _) => pure(None, stmt);
    //     case If(_, thenStmt, elseStmt, _) => (failIfNotReturning(thenStmt) ~> failIfNotReturning(elseStmt)).as((None, stmt));
    //     case _ => fail("Bruh")
    // }
    def failIfNotReturning(stmt: Stmt): Parsley[(Option[Stmt], Stmt)] = stmt match {
        case Sequence(init, last) =>
            failIfNotReturning(last).as((Some(init), last))
        case Block(subStmt) =>
            // A block "begin statements end". Check the block's "subStmt" in the same way
            failIfNotReturning(subStmt)
        case Return(_, _) | Exit(_, _) =>
            pure(None, stmt);
        case If(_, thenStmt, elseStmt, _) =>
            (failIfNotReturning(thenStmt) ~> failIfNotReturning(elseStmt))
            .as((None, stmt))
        case _ =>
            fail("Bruh") 
        }

    lazy val basicStmt: Parsley[Stmt] =
        "skip".map(_ => Skip()) // Want to remove those brackets, jamie showed how to somewhere iirc - Tanish                quack quack you found a secret ducc :0 Congrats!
        | atomic(Create(typeExpr, ident <~ "=", rvalue, pos.map {case (line, col) => Position(line, col)}))
        | Assign(lvalue <~ "=", rvalue, pos.map {case (line, col) => Position(line, col)})
        | Read("read" ~> lvalue, pos.map {case (line, col) => Position(line, col)})
        | Free("free" ~> expr, pos.map {case (line, col) => Position(line, col)}) 
        | Return("return" ~> expr, pos.map {case (line, col) => Position(line, col)})
        | Exit("exit" ~> expr, pos.map {case (line, col) => Position(line, col)}) 
        | Print("print" ~> expr)
        | Println("println" ~> expr)
    lazy val ifStmt: Parsley[Stmt] = 
        If("if" ~> expr, "then" ~> stmt, "else" ~> stmt <~ "fi",
        pos.map {case (line, col) => Position(line, col)})
    lazy val whileStmt: Parsley[Stmt] = 
        While("while" ~> expr, "do" ~> stmt <~ "done",
        pos.map {case (line, col) => Position(line, col)})
    lazy val blockStmt: Parsley[Stmt] = 
        Block("begin" ~> stmt <~ "end")
    // A single statement without sequences
    lazy val singleStmt: Parsley[Stmt] =
        basicStmt 
        | ifStmt 
        | whileStmt 
        | blockStmt
    // Handle sequences by parsing multiple statements separated by semicolons
    lazy val stmt: Parsley[Stmt] = 
        (singleStmt <~> many(";" ~> singleStmt)).map { case (first, rest) =>
            rest.foldLeft(first)(Sequence.apply)
        }
    lazy val returnStmt: Parsley[Stmt] =
        Return("return" ~> expr, pos.map {case (line, col) => Position(line, col)})
        | Exit("exit" ~> expr, pos.map {case (line, col) => Position(line, col)})
        | If("if" ~> expr, "then" ~> returnStmt, "else" ~> returnStmt <~ "fi",
        pos.map {case (line, col) => Position(line, col)})
    

    // EXPRESSIONS
    lazy val expr: Parsley[Expr] = precedence(atom) (
        // Ops(Prefix)(
        //     (Not.fromWithPosition("!")) |
        //     (Neg.fromWithPosition("-")) |
        //     (Len.fromWithPosition("len")) |
        //     (Ord.fromWithPosition("ord")) |
        //     (Chr.fromWithPosition("chr"))
        // ),
        // Ops(InfixL)(
        //     ((Mul.fromWithPosition("*")) | (Div.fromWithPosition("/")) | (Mod.fromWithPosition("%"))
        //     <~ atom.explain("missing right operand"))
        // ),
        // Ops(InfixL)(
        //     ((Add.fromWithPosition("+")) | (Sub.fromWithPosition("-"))
        //     <~ atom.explain("missing right operand"))
        // ),
        // Ops(InfixN)(
        //     (GT.fromWithPosition(">")) | (GTE.fromWithPosition(">=")) |
        //     (LT.fromWithPosition("<")) | (LTE.fromWithPosition("<="))
        // ),
        // Ops(InfixN)(
        //     (EQ.fromWithPosition("==")) | (NEQ.fromWithPosition("!="))
        // ),
        // Ops(InfixR)(
        //     (And.fromWithPosition("&&"))
        // ),
        // Ops(InfixR)(
        //     (Or.fromWithPosition("||"))
        // )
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
        | Ident(ident <~ notFollowedBy("(").explain("Function calls are not allowed in expressions"),
           pos.map {case (line, col) => Position(line, col)})
        | ("*" <|> "/" <|> "%" <|> "+" <|> "-") ~> fail("Binary operator missing left operand")
        | "(" ~> expr <~ ")"

    lazy val arrayElem: Parsley[ArrayElem] = 
        atomic(ArrayElem(ident, some("[" ~> expr <~ "]"), pos.map {case (line, col) => Position(line, col)}))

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
        atomic(ArrayElemL(ident, some("[" ~> expr <~ "]"), pos.map {case (line, col) => Position(line, col)}))| 
        IdentL(
            ident.flatMap(id => 
            notFollowedBy("(").map(_ => id) <|> 
                fail(s"Invalid function call '$id': function declarations require separate return type and function name")
             ), pos.map {case (line, col) => Position(line, col)})
        | 
        (pairElem <~> pos).map { case ((fst, snd), (line, col)) => 
            PairElem(fst, snd, Position(line, col))
    }
    
    lazy val rvalue: Parsley[RValue] = 
        ("call" ~> ident <~> "(" ~> (argList | pure(Nil)) <~ ")" <~> pos).map { 
                case ((f, args), (line, col)) => CallR(f, args, Position(line, col))
            }|
        (ArrayLiterR(arrayLiter <~ notFollowedBy("++").explain("Array concatenation operator '++' not supported in WACC"), 
          pos.map {case (line, col) => Position(line, col)})) 
        | ExprR(expr)
        | ("newpair" ~> "(" ~> expr <~> "," ~> expr <~ ")").map { case (f, s) => NewPairR(f, s) } 
        | (pairElem <~> pos).map { case ((fst, snd), (line, col)) => 
            PairElem(fst, snd, Position(line, col))}
        
    lazy val argList: Parsley[List[Expr]] = 
        sepBy1(expr, ",")           // SepBy1 i think??? - Tanish
    
    lazy val pairElem: Parsley[(String, LValue)] = 
        ("fst" ~> lvalue).map("fst" -> _) 
        | ("snd" ~> lvalue).map("snd" -> _)

    lazy val arrayLiter: Parsley[List[Expr]] = 
        "[" ~> sepBy(expr, ",") <~ "]"
}
