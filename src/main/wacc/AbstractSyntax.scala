package wacc
import parsley.generic
// ----- AST Definitions (case classes)

// PROGRAM STRUCTURE
// Program
case class Program(funcs: List[Function], stmt: Stmt)
object Program extends generic.ParserBridge2[List[Function], Stmt, Program]
// Function
case class Function(typex: SynType, name: String, params: Option[ParamList], body: Stmt, returnS: Stmt) extends Stmt
object Function extends generic.ParserBridge5[SynType, String, Option[ParamList], Stmt, Stmt, Function]
// Param, Param list
case class Param(typex: SynType, name: String)
object Param extends generic.ParserBridge2[SynType, String, Param]
case class ParamList(params: List[Param])
object ParamList extends generic.ParserBridge1[List[Param], ParamList]

// Use case classes for operators - we should not be representing them as strings
sealed trait UnaryOperator extends Expr
case class Not(expr: Expr) extends UnaryOperator
case class Neg(expr: Expr) extends UnaryOperator
case class Len(expr: Expr) extends UnaryOperator
case class Ord(expr: Expr) extends UnaryOperator
case class Chr(expr: Expr) extends UnaryOperator

object Not extends generic.ParserBridge1[Expr, Not]
object Neg extends generic.ParserBridge1[Expr, Neg]
object Len extends generic.ParserBridge1[Expr, Len]
object Ord extends generic.ParserBridge1[Expr, Ord]
object Chr extends generic.ParserBridge1[Expr, Chr]



sealed trait BinaryOperator extends Expr
case class Add(left: Expr, right: Expr) extends BinaryOperator
case class Sub(left: Expr, right: Expr) extends BinaryOperator
case class Mul(left: Expr, right: Expr) extends BinaryOperator
case class Div(left: Expr, right: Expr) extends BinaryOperator
case class Mod(left: Expr, right: Expr) extends BinaryOperator
case class GT(left: Expr, right: Expr) extends BinaryOperator
case class GTE(left: Expr, right: Expr) extends BinaryOperator
case class LT(left: Expr, right: Expr) extends BinaryOperator
case class LTE(left: Expr, right: Expr) extends BinaryOperator
case class EQ(left: Expr, right: Expr) extends BinaryOperator
case class NEQ(left: Expr, right: Expr) extends BinaryOperator
case class And(left: Expr, right: Expr) extends BinaryOperator
case class Or(left: Expr, right: Expr) extends BinaryOperator

object Add extends generic.ParserBridge2[Expr, Expr, Add]
object Sub extends generic.ParserBridge2[Expr, Expr, Sub]
object Mul extends generic.ParserBridge2[Expr, Expr, Mul]
object Div extends generic.ParserBridge2[Expr, Expr, Div]
object Mod extends generic.ParserBridge2[Expr, Expr, Mod]
object GT extends generic.ParserBridge2[Expr, Expr, GT]
object GTE extends generic.ParserBridge2[Expr, Expr, GTE]
object LT extends generic.ParserBridge2[Expr, Expr, LT]
object LTE extends generic.ParserBridge2[Expr, Expr, LTE]
object EQ extends generic.ParserBridge2[Expr, Expr, EQ]
object NEQ extends generic.ParserBridge2[Expr, Expr, NEQ]
object And extends generic.ParserBridge2[Expr, Expr, And]
object Or extends generic.ParserBridge2[Expr, Expr, Or]



// EXPRESSIONS
sealed trait Expr
case class IntLiter(value: Int) extends Expr
case class BoolLiter(value: Boolean) extends Expr
case class CharLiter(value: Char) extends Expr
case class StrLiter(value: String) extends Expr
case class PairLiter(value: String) extends Expr
case class Ident(name: String) extends Expr
case class ArrayElem(ident: String, indices: List[Expr]) extends Expr

object IntLiter extends generic.ParserBridge1[Int, IntLiter]
object BoolLiter extends generic.ParserBridge1[Boolean, BoolLiter]
object CharLiter extends generic.ParserBridge1[Char, CharLiter]
object StrLiter extends generic.ParserBridge1[String, StrLiter]
object PairLiter extends generic.ParserBridge1[String, PairLiter]
object Ident extends generic.ParserBridge1[String, Ident]
object ArrayElem extends generic.ParserBridge2[String, List[Expr], ArrayElem]

// STATEMENTS
sealed trait Stmt
case class Skip() extends Stmt
case class Create(typex: SynType, name: String, rhs: RValue) extends Stmt
case class Assign(lhs: LValue, rhs: RValue) extends Stmt
case class Read(lhs: LValue) extends Stmt
case class Free(expr: Expr) extends Stmt
case class Return(expr: Expr) extends Stmt
case class Exit(expr: Expr) extends Stmt
case class Print(expr: Expr) extends Stmt
case class Println(expr: Expr) extends Stmt
case class If(cond: Expr, thenStmt: Stmt, elseStmt: Stmt) extends Stmt
case class While(cond: Expr, body: Stmt) extends Stmt
case class Block(stmt: Stmt) extends Stmt
case class Sequence(first: Stmt, second: Stmt) extends Stmt

// Missing Skip
object Create extends generic.ParserBridge3[SynType, String, RValue, Create]
object Assign extends generic.ParserBridge2[LValue, RValue, Assign]
object Read extends generic.ParserBridge1[LValue, Read]
object Free extends generic.ParserBridge1[Expr, Free]
object Return extends generic.ParserBridge1[Expr, Return]
object Exit extends generic.ParserBridge1[Expr, Exit]
object Print extends generic.ParserBridge1[Expr, Print]
object Println extends generic.ParserBridge1[Expr, Println]
object If extends generic.ParserBridge3[Expr, Stmt, Stmt, If]
object While extends generic.ParserBridge2[Expr, Stmt, While]
object Block extends generic.ParserBridge1[Stmt, Block]
object Sequence extends generic.ParserBridge2[Stmt, Stmt, Sequence]

sealed trait LValue
case class IdentL(name: String) extends LValue
case class ArrayElemL(array: String, indices: List[Expr]) extends LValue

object IdentL extends generic.ParserBridge1[String, IdentL]
object ArrayElemL extends generic.ParserBridge2[String, List[Expr], ArrayElemL]

sealed trait RValue
case class PairElem(fst: String, snd: LValue) extends RValue, LValue

case class ExprR(expr: Expr) extends RValue
case class ArrayLiterR(elems: List[Expr]) extends RValue
case class NewPairR(fst: Expr, snd: Expr) extends RValue
case class CallR(func: String, args: List[Expr]) extends RValue

// Missing PairElem, NewPairR, CallR
object ExprR extends generic.ParserBridge1[Expr, ExprR]
object ArrayLiterR extends generic.ParserBridge1[List[Expr], ArrayLiterR]