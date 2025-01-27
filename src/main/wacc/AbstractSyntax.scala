package wacc
// ----- AST Definitions (case classes)
import parsley.generic

// PROGRAM STRUCTURE
// Program
// Function
// Param , param list??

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
case class Function(typex: SynType, name: String, params: List[String], body: Stmt) extends Stmt

sealed trait LValue
case class IdentL(name: String) extends LValue
case class ArrayElemL(array: String, indices: List[Expr]) extends LValue

sealed trait RValue
case class PairElem(fst: String, snd: LValue) extends RValue, LValue

case class ExprR(expr: Expr) extends RValue
case class ArrayLiterR(elems: List[Expr]) extends RValue
case class NewPairR(fst: Expr, snd: Expr) extends RValue
case class CallR(func: String, args: List[Expr]) extends RValue


// EXPRESSION PARSER BRIDGES
// object UnaryOperator extends generic.ParserBridge1[String, UnaryOperator] {
//     def apply(op: String): UnaryOperator = op match {
//         case "!"   => Not
//         case "-"   => Negate
//         case "len" => Len
//         case "ord" => Ord
//         case "chr" => Chr
//     }
// }