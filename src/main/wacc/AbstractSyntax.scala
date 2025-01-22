package wacc
// ----- AST Definitions (case classes)

// PROGRAM STRUCTURE
// Program
// Function
// Param , param list??

// EXPRESSIONS
sealed trait Expr
case class IntLiter(value: BigInt) extends Expr
case class BoolLiter(value: Boolean) extends Expr
case class CharLiter(value: Char) extends Expr
case class StrLiter(value: String) extends Expr
case class PairLiter(value: String) extends Expr
case class Ident(name: String) extends Expr
case class ArrayElem(ident: String, indices: List[Expr]) extends Expr
case class UnaryOp(op: String, expr: Expr) extends Expr
case class BinaryOp(left: Expr, op: String, right: Expr) extends Expr

// TYPES 
sealed trait Type
case class BaseType(name: String) extends Type
case class ArrayType(elemType: Type) extends Type
case class PairType(first: Type, second: Type) extends Type

// STATEMENTS
sealed trait Stmt
case class Skip() extends Stmt
case class Create(typex: Type, name: String, rhs: RValue) extends Stmt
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
case class Function(typex: Type, name: String, params: List[String], body: Stmt) extends Stmt

sealed trait LValue
case class IdentL(name: String) extends LValue
case class ArrayElemL(array: String, indices: List[Expr]) extends LValue

sealed trait RValue
case class PairElem(fst: String, snd: LValue) extends RValue, LValue

case class ExprR(expr: Expr) extends RValue
case class ArrayLiterR(elems: List[Expr]) extends RValue
case class NewPairR(fst: Expr, snd: Expr) extends RValue
case class CallR(func: String, args: List[Expr]) extends RValue
