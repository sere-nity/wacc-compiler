package wacc
import parsley.generic
// ----- AST Definitions (case classes)
import parsley.Parsley
import parsley.position.pos
import parsley.character.string
import wacc.WACClexer.lexer
import parsley.generic

// import lexer.implicits.implicitSymbol

// PROGRAM STRUCTURE
// Program
case class Program(funcs: List[Function], stmt: Stmt)
object Program extends generic.ParserBridge2[List[Function], Stmt, Program]
// Function
// Bonus FAQ!! People frequently ask me - "Why, oh why, is `body` a tuple of `Stmt`s?"
//  That's a fantastic question!!! The fantastic answer to that fantastic question
//  is simply 'to provide the ability for the semantic checker to get the returning
//  `Stmt` by itself'! `body._1` is the returning `Stmt`, and `body._0` is the rest!!
case class Function(typex: SynType, name: String, params: List[Param], body: (Option[Stmt], Stmt)) extends Stmt
object Function extends generic.ParserBridge4[SynType, String, List[Param], (Option[Stmt], Stmt), Function]
// Param, Param list
case class Param(typex: SynType, name: String)
object Param extends generic.ParserBridge2[SynType, String, Param]

trait PositionedParserBridge1[A, B] extends generic.ParserBridge1[A, B] {
  def fromWithPosition(keyword: String): Parsley[A => B] = {
    (pos <~ lexer.lexeme.symbol(keyword)).map { case (line, col) =>
      (a: A) => applyWithPosition(a, Position(line, col))
    }
  }
  def applyWithPosition(a: A, pos: Position): B
}

// Use case classes for operators - we should not be representing them as strings
sealed trait UnaryOperator extends Expr
case class Not(expr: Expr, pos: Position) extends UnaryOperator
case class Neg(expr: Expr, pos: Position) extends UnaryOperator
case class Len(expr: Expr, pos: Position) extends UnaryOperator
case class Ord(expr: Expr, pos: Position) extends UnaryOperator
case class Chr(expr: Expr, pos: Position) extends UnaryOperator

object Not extends PositionedParserBridge1[Expr, Not] {
  override def apply(expr: Expr): Not = Not(expr, Position(0, 0))
  override def applyWithPosition(expr: Expr, pos: Position): Not = Not(expr, pos)
}

object Neg extends PositionedParserBridge1[Expr, Neg] {
  override def apply(expr: Expr): Neg = Neg(expr, Position(0, 0))
  override def applyWithPosition(expr: Expr, pos: Position): Neg = Neg(expr, pos)
}


object Len extends PositionedParserBridge1[Expr, Len] {
  override def apply(expr: Expr): Len = Len(expr, Position(0, 0))
  override def applyWithPosition(expr: Expr, pos: Position): Len = Len(expr, pos)
}

object Ord extends PositionedParserBridge1[Expr, Ord] {
  override def apply(expr: Expr): Ord = Ord(expr, Position(0, 0))
  override def applyWithPosition(expr: Expr, pos: Position): Ord = Ord(expr, pos)
}

object Chr extends PositionedParserBridge1[Expr, Chr] {
  override def apply(expr: Expr): Chr = Chr(expr, Position(0, 0))
  override def applyWithPosition(expr: Expr, pos: Position): Chr = Chr(expr, pos)
}



trait PositionedParserBridge2[A, B, C] extends generic.ParserBridge2[A, B, C] {
  def fromWithPosition(keyword: String): Parsley[(A, B) => C] = {
    (pos <~ lexer.lexeme.symbol(keyword)).map { case (line, col) =>
      (a: A, b: B) => applyWithPosition(a, b, Position(line, col))
    }
  }
  def applyWithPosition(a: A, b: B, pos: Position): C
}

sealed trait BinaryOperator extends Expr
case class Add(left: Expr, right: Expr, pos: Position) extends BinaryOperator
case class Sub(left: Expr, right: Expr, pos: Position) extends BinaryOperator
case class Mul(left: Expr, right: Expr, pos: Position) extends BinaryOperator
case class Div(left: Expr, right: Expr, pos: Position) extends BinaryOperator
case class Mod(left: Expr, right: Expr, pos: Position) extends BinaryOperator
case class GT(left: Expr, right: Expr, pos: Position) extends BinaryOperator
case class GTE(left: Expr, right: Expr, pos: Position) extends BinaryOperator
case class LT(left: Expr, right: Expr, pos: Position) extends BinaryOperator
case class LTE(left: Expr, right: Expr, pos: Position) extends BinaryOperator
case class EQ(left: Expr, right: Expr, pos: Position) extends BinaryOperator
case class NEQ(left: Expr, right: Expr, pos: Position) extends BinaryOperator
case class And(left: Expr, right: Expr, pos: Position) extends BinaryOperator
case class Or(left: Expr, right: Expr, pos: Position) extends BinaryOperator

object Add extends PositionedParserBridge2[Expr, Expr, Add] {
  override def apply(left: Expr, right: Expr): Add = Add(left, right, Position(0, 0))
  override def applyWithPosition(left: Expr, right: Expr, pos: Position): Add = Add(left, right, pos)
}

object Sub extends PositionedParserBridge2[Expr, Expr, Sub] {
  override def apply(left: Expr, right: Expr): Sub = Sub(left, right, Position(0, 0))
  override def applyWithPosition(left: Expr, right: Expr, pos: Position): Sub = Sub(left, right, pos)
}

object Mul extends PositionedParserBridge2[Expr, Expr, Mul] {
  override def apply(left: Expr, right: Expr): Mul = Mul(left, right, Position(0, 0))
  override def applyWithPosition(left: Expr, right: Expr, pos: Position): Mul = Mul(left, right, pos)
}

object Div extends PositionedParserBridge2[Expr, Expr, Div] {
  override def apply(left: Expr, right: Expr): Div = Div(left, right, Position(0, 0))
  override def applyWithPosition(left: Expr, right: Expr, pos: Position): Div = Div(left, right, pos)
}

object Mod extends PositionedParserBridge2[Expr, Expr, Mod] {
  override def apply(left: Expr, right: Expr): Mod = Mod(left, right, Position(0, 0))
  override def applyWithPosition(left: Expr, right: Expr, pos: Position): Mod = Mod(left, right, pos)
}

object GT extends PositionedParserBridge2[Expr, Expr, GT] {
  override def apply(left: Expr, right: Expr): GT = GT(left, right, Position(0, 0))
  override def applyWithPosition(left: Expr, right: Expr, pos: Position): GT = GT(left, right, pos)
}

object GTE extends PositionedParserBridge2[Expr, Expr, GTE] {
  override def apply(left: Expr, right: Expr): GTE = GTE(left, right, Position(0, 0))
  override def applyWithPosition(left: Expr, right: Expr, pos: Position): GTE = GTE(left, right, pos)
}

object LT extends PositionedParserBridge2[Expr, Expr, LT] {
  override def apply(left: Expr, right: Expr): LT = LT(left, right, Position(0, 0))
  override def applyWithPosition(left: Expr, right: Expr, pos: Position): LT = LT(left, right, pos)
}

object LTE extends PositionedParserBridge2[Expr, Expr, LTE] {
  override def apply(left: Expr, right: Expr): LTE = LTE(left, right, Position(0, 0))
  override def applyWithPosition(left: Expr, right: Expr, pos: Position): LTE = LTE(left, right, pos)
}

object EQ extends PositionedParserBridge2[Expr, Expr, EQ] {
  override def apply(left: Expr, right: Expr): EQ = EQ(left, right, Position(0, 0))
  override def applyWithPosition(left: Expr, right: Expr, pos: Position): EQ = EQ(left, right, pos)
}

object NEQ extends PositionedParserBridge2[Expr, Expr, NEQ] {
  override def apply(left: Expr, right: Expr): NEQ = NEQ(left, right, Position(0, 0))
  override def applyWithPosition(left: Expr, right: Expr, pos: Position): NEQ = NEQ(left, right, pos)
}

object And extends PositionedParserBridge2[Expr, Expr, And] {
  override def apply(left: Expr, right: Expr): And = And(left, right, Position(0, 0))
  override def applyWithPosition(left: Expr, right: Expr, pos: Position): And = And(left, right, pos)
}

object Or extends PositionedParserBridge2[Expr, Expr, Or] {
  override def apply(left: Expr, right: Expr): Or = Or(left, right, Position(0, 0))
  override def applyWithPosition(left: Expr, right: Expr, pos: Position): Or = Or(left, right, pos)
}




// EXPRESSIONS
sealed trait Expr
case class IntLiter(value: Int) extends Expr
case class BoolLiter(value: Boolean) extends Expr
case class CharLiter(value: Char) extends Expr
case class StrLiter(value: String) extends Expr
case class PairLiter(value: String) extends Expr
case class Ident(name: String, pos: Position) extends Expr
case class ArrayElem(ident: String, indices: List[Expr], pos: Position) extends Expr

object IntLiter extends generic.ParserBridge1[Int, IntLiter]
object BoolLiter extends generic.ParserBridge1[Boolean, BoolLiter]
object CharLiter extends generic.ParserBridge1[Char, CharLiter]
object StrLiter extends generic.ParserBridge1[String, StrLiter]
object PairLiter extends generic.ParserBridge1[String, PairLiter]
object Ident extends generic.ParserBridge2[String, Position, Ident]
object ArrayElem extends generic.ParserBridge3[String, List[Expr], Position, ArrayElem]

// STATEMENTS
sealed trait Stmt
case class Skip() extends Stmt
case class Create(typex: SynType, name: String, rhs: RValue, pos: Position) extends Stmt
case class Assign(lhs: LValue, rhs: RValue, pos: Position) extends Stmt
case class Read(lhs: LValue, pos: Position) extends Stmt
case class Free(expr: Expr, pos: Position) extends Stmt
case class Return(expr: Expr, pos: Position) extends Stmt
case class Exit(expr: Expr, pos: Position) extends Stmt
case class Print(expr: Expr) extends Stmt
case class Println(expr: Expr) extends Stmt
case class If(cond: Expr, thenStmt: Stmt, elseStmt: Stmt, pos: Position) extends Stmt
case class While(cond: Expr, body: Stmt, pos: Position) extends Stmt
case class Block(stmt: Stmt) extends Stmt
case class Sequence(first: Stmt, second: Stmt) extends Stmt

// Missing Skip
object Create extends generic.ParserBridge4[SynType, String, RValue, Position, Create]
object Assign extends generic.ParserBridge3[LValue, RValue, Position, Assign]
object Read extends generic.ParserBridge2[LValue, Position, Read]
object Free extends generic.ParserBridge2[Expr, Position, Free]
object Return extends generic.ParserBridge2[Expr, Position, Return]
object Exit extends generic.ParserBridge2[Expr, Position, Exit]
object Print extends generic.ParserBridge1[Expr, Print]
object Println extends generic.ParserBridge1[Expr, Println]
object If extends generic.ParserBridge4[Expr, Stmt, Stmt, Position, If]
object While extends generic.ParserBridge3[Expr, Stmt, Position, While]
object Block extends generic.ParserBridge1[Stmt, Block]
object Sequence extends generic.ParserBridge2[Stmt, Stmt, Sequence]

sealed trait LValue
case class IdentL(name: String, pos: Position) extends LValue
case class ArrayElemL(array: String, indices: List[Expr], pos: Position) extends LValue

object IdentL extends generic.ParserBridge2[String, Position, IdentL]
object ArrayElemL extends generic.ParserBridge3[String, List[Expr], Position, ArrayElemL]

sealed trait RValue
case class PairElem(fst: String, snd: LValue, pos: Position) extends RValue, LValue

case class ExprR(expr: Expr) extends RValue
case class ArrayLiterR(elems: List[Expr], pos: Position) extends RValue
case class NewPairR(fst: Expr, snd: Expr) extends RValue
case class CallR(func: String, args: List[Expr], pos: Position) extends RValue

// Missing PairElem, NewPairR, CallR
object PairElem extends generic.ParserBridge3[String, LValue, Position, PairElem]
object ExprR extends generic.ParserBridge1[Expr, ExprR]
object ArrayLiterR extends generic.ParserBridge2[List[Expr], Position, ArrayLiterR]
object CallR extends generic.ParserBridge3[String, List[Expr], Position, CallR]