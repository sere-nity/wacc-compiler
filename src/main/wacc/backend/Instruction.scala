package wacc

// INTERNAL PROGRAM REPRESENTATION OF INSTRUCTIONS
sealed trait Instruction

case class DataSection(
  data: List[(String)]
) extends Instruction
case class Align(n: Int) extends Instruction
case class TextSection() extends Instruction
case class Global(name: String) extends Instruction
case class Label(name: String) extends Instruction

// STP
case class StorePair(
  reg1: Register,
  reg2: Register, 
  base: Register, 
  offset: Int,
  writeBack: Boolean,    // For '!' suffix (pre-increment)
  postIncrement: Boolean // For post-increment
) extends Instruction

// Store Instructions
case class Store(reg: Register, base: Register, offset: Int) extends Instruction
case class StoreUnscaled(reg: Register, base: Register, offset: Int) extends Instruction

// LDP
case class LoadPair(
  reg1: Register,
  reg2: Register,
  base: Register,
  offset: Int,
  writeBack: Boolean,    // For '!' suffix (pre-increment)
  postIncrement: Boolean // For post-increment
) extends Instruction

// LDUR
case class LoadUnscaled(reg: Register, base: Register, offset: Int) extends Instruction



// Printing - requires the value to be in X0 register

// MOV
sealed trait Move extends Instruction
// Move32 or 64 is determined by the size of the DESTINATION register
case class Move32(dest: Register, src: Operand) extends Move
case class Move64(dest: Register, src: Operand) extends Move

case class SetAdrPC(dest: Register, src: Operand) extends Move

// Branching
case class Branch(label: String) extends Instruction
case class BranchLink(label: String) extends Instruction
case class BranchConditional(cond: Condition, label: String) extends Instruction

case class ReturnInstr() extends Instruction

sealed trait Operand
case class ImmediateValue(value: Int) extends Operand
case class RegisterOperand(reg: Register) extends Operand
case class LabelOperand(label: String) extends Operand

case class PrintFunction(types: List[SemType]) extends Instruction
case class ReadFunction(types: List[SynType]) extends Instruction
case class PrintLnFunction() extends Instruction
case class Overflow() extends Instruction
case class DivZeroError() extends Instruction
case class BadChar() extends Instruction
case class Malloc() extends Instruction
case class ArrayOutOfBounds() extends Instruction
case class IntArrStore() extends Instruction
case class CharBoolArrStore() extends Instruction
case class StrArrStore() extends Instruction
case class IntArrLoad() extends Instruction
case class CharBoolArrLoad() extends Instruction
case class StrArrLoad() extends Instruction

/* Opeation assembly instructions */
sealed trait Operation extends Instruction
case class AddInstr(dest: Register, src1: Register, src2: Operand) extends Operation
case class Compare(reg1: Register, src2: Operand) extends Operation
case class CompareSet(dest: Register, cond: Condition) extends Operation
case class CompareForMul(dest1: Register, dest2: Register, label: Operand) extends Operation
case class AddS(dest: Register, src1: Register, src2: Operand) extends Operation
case class SubS(dest: Register, src1: Register, src2: Operand) extends Operation
case class NegS(dest: Register, src: Operand) extends Operation
case class SMul(dest: Register, src1: Register, src2: Operand) extends Operation
case class StDiv(dest: Register, src1: Operand, src2: Operand) extends Operation
case class MSub(des:Register, div: Register, src1: Operand, src2: Operand) extends Operation
case class Test(dest: Register, against: Operand) extends Operation
case class Csel(dest: Register, src1: Register, src2: Register, cond: Condition) extends Operation


enum Condition extends Operand:
  case eq, ne, cs, cc, mi, pl, vs, vc, hi, ls, ge, lt, gt, le

case class Comment(comment: String) extends Instruction