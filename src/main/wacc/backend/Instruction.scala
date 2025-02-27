package wacc

// INTERNAL PROGRAM REPRESENTATION OF INSTRUCTIONS
sealed trait Instruction

case class DataSection(
  data: List[(String)]
) extends Instruction
case class Align(n: Int) extends Instruction {
  // check alignement is a power of 2 
  require(n == 1 || n == 2 || n == 4 || n == 8 || n == 16,
    s"Align($n) is unusual alignment—expected power of 2 up to 16.")
}
case class TextSection() extends Instruction
case class Global(name: String) extends Instruction
case class Label(name: String) extends Instruction

case class WordValue(int: Int) extends Instruction
case class AsciiValue(str: String) extends Instruction

sealed trait MemoryOperand
case class ImmOffset(base: Register, offset: Int) extends MemoryOperand
case class RegOffset(base: Register, index: Register, shift: Int) extends MemoryOperand

sealed trait StoreSize
case object ByteSize   extends StoreSize  // strb - 8 bit
case object HalfSize   extends StoreSize  // strh - 16 bit 
case object WordSize   extends StoreSize  // str wX - 32 bit 
case object DoubleSize extends StoreSize  // str xX - 64 bit

case class StoreInstr(size: StoreSize, src: Register, address: MemoryOperand, unscaled: Boolean = false) extends Instruction {
  // VALIDATION
}


// STP
case class StorePair(
  reg1: Register,
  reg2: Register, 
  base: Register, 
  offset: Int,
  writeBack: Boolean,    // For '!' suffix (pre-increment)
  postIncrement: Boolean // For post-increment
) extends Instruction {
    // if we do a push/pop with sp, offset must be multiple of 16
  if ((writeBack || postIncrement) && base == SP) {
    require(offset % 16 == 0,
      s"StorePair offset must be multiple of 16 when writeBack/postIncrement with SP, got $offset")
  }
}

// Store Instructions
// Jamie said that have a single store instruction that can handle all the different types of stores
// by having a "size" parameter
// Do for all other instructions where possible


// case class Store(reg: Register, base: Register, offset: Int) extends Instruction {
// }
// store with scaled index: str wREG, [xBASE, xINDEX, lsl #shift]
// case class StoreScaled(src: Register, base: Register, index: Register, shift: Int) extends Instruction
// // STRUB
// case class StoreUnscaled(reg: Register, base: Register, offset: Int) extends Instruction

// // Byte store (8-bit) - STRB with immediate offset
// case class StoreByte(reg: Register, base: Register, offset: Int) extends Instruction
// case class StoreByteReg(src: Register, base: Register, index: Register) extends Instruction
// // Halfword store (16-bit) - STRH
// case class StoreHalfword(reg: Register, base: Register, offset: Int) extends Instruction

// LDP
case class LoadPair(
  reg1: Register,
  reg2: Register,
  base: Register,
  offset: Int,
  writeBack: Boolean,    // For '!' suffix (pre-increment)
  postIncrement: Boolean // For post-increment
) extends Instruction

case class LoadInstr(size: StoreSize, dest: Register, address: MemoryOperand, unscaled: Boolean = false) extends Instruction {
  // VALIDATION
}

// Load Instructions
// Word load (32-bit) - LDR
// case class LoadScaled(dest: Register, base: Register, index: Register, shift: Int) extends Instruction
// // Byte load (8-bit) with zero extension - LDRB
// case class LoadByte(reg: Register, base: Register, offset: Int) extends Instruction
// case class LoadByteReg(dest: Register, base: Register, index: Register) extends Instruction
// // Byte load (8-bit) with sign extension - LDRSB
// case class LoadSignedByte(reg: Register, base: Register, offset: Int) extends Instruction
// // Halfword load (16-bit) with zero extension - LDRH
// case class LoadHalfword(reg: Register, base: Register, offset: Int) extends Instruction
// // Halfword load (16-bit) with sign extension - LDRSH
// case class LoadSignedHalfword(reg: Register, base: Register, offset: Int) extends Instruction
// // LDUR
// case class LoadUnscaled(reg: Register, base: Register, offset: Int) extends Instruction



sealed trait Operand
case class ImmediateValue(value: Int) extends Operand
case class RegisterOperand(reg: Register) extends Operand
case class LabelOperand(label: String) extends Operand
// MOV

// Move32 or 64 is determined by the size of the DESTINATION register
case class Move(dest: Register, src: Operand) extends Instruction
object Move {
  def apply(destReg: Register, src: Operand) = {
    src match {
      case RegisterOperand(srcReg) => {
        // If the two registers are not of the same type (i.e. one of them is 32-bit) cast them to 32-bit
        if (is32Bit(destReg) != is32Bit(srcReg)) {
          new Move(get32BitRegister(destReg), RegisterOperand(get32BitRegister(srcReg)))
        } else {
          new Move(destReg, src)
        }
      }
      case _ => new Move(destReg, src)
    }
  }
}

case class SetAdrPC(dest: Register, src: Operand) extends Instruction
case class SetAdr(dest: Register, src: Operand) extends Instruction

// Branching
case class Branch(labelOp: LabelOperand) extends Instruction
case class BranchLink(labelOp: LabelOperand) extends Instruction
case class BranchConditional(cond: Condition, labelOp: LabelOperand) extends Instruction

case class CompareAndBranchZero(reg: Register, labelOp: LabelOperand) extends Instruction

case class ReturnInstr() extends Instruction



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
case class SubInstr(dest: Register, src1: Register, src2: Operand) extends Operation


enum Condition:
  case eq, ne, cs, cc, mi, pl, vs, vc, hi, ls, ge, lt, gt, le

case class Comment(comment: String) extends Instruction


// Jamie also talked about how our Instructions should ensure that 
// the operands theyre given are valid, for eg
// Mov only allows 12 bit immediates, so we should check that instead of 
// allowing the program to fault at assembly
// Im not sure how important this whole thing is but can do if theres time