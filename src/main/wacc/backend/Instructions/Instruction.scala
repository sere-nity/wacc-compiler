package wacc



/* -- INTERNAL PROGRAM REPRESENTATION OF INSTRUCTIONS -- */
sealed trait Instruction

case class DataSection(
  data: List[(String)]
) extends Instruction
case class Align(n: Int) extends Instruction {
  // check alignement is a power of 2 
  require(isPowerOfTwo(n) && n <= MAX_ALIGNMENT,
    s"Align($n) is unusual alignment—expected power of 2 up to $MAX_ALIGNMENT.")
  def isPowerOfTwo(n: Int): Boolean = 
    n > 0 && (n & (n - 1)) == 0
}
case class TextSection() extends Instruction
case class Global(name: String) extends Instruction
case class Label(name: String) extends Instruction

case class WordValue(int: Int) extends Instruction
case class AsciiValue(str: String) extends Instruction

sealed trait MemoryOperand
case class ImmOffset(base: Register, offset: Int) extends MemoryOperand
case class RegOffset(base: Register, index: Register, shift: Int) extends MemoryOperand

// sealed trait StoreSize
// case object ByteSize   extends StoreSize  // strb - 8 bit
// case object HalfSize   extends StoreSize  // strh - 16 bit 
// case object WordSize   extends StoreSize  // str wX - 32 bit 
// case object DoubleSize extends StoreSize  // str xX - 64 bit

sealed trait StoreSize {
  def bytes: Int
}
case object ByteSize extends StoreSize {
  val bytes: Int = 1
}
case object HalfSize extends StoreSize {
  val bytes: Int = 2
}
case object WordSize extends StoreSize {
  val bytes: Int = 4
}
case object DoubleSize extends StoreSize {
  val bytes: Int = 8
}


case class StoreInstr(size: StoreSize, src: Register, address: MemoryOperand, unscaled: Boolean = false) extends Instruction {
  // VALIDATION
  // check that the register is the correct size for the store
  validateRegisterSize(src, size)
  validateMemoryOperand(address, unscaled, size)
  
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
    require(offset % STACK_ALIGNMENT == 0,
      s"StorePair offset must be multiple of 16 when writeBack/postIncrement with SP, got $offset")
  }
}

case class LoadInstr(size: StoreSize, dest: Register, address: MemoryOperand, unscaled: Boolean = false) extends Instruction {
  // VALIDATION
  validateRegisterSize(dest, size)
  validateMemoryOperand(address, unscaled, size)
}
// LDP
case class LoadPair(
  reg1: Register,
  reg2: Register,
  base: Register,
  offset: Int,
  writeBack: Boolean,    // For '!' suffix (pre-increment)
  postIncrement: Boolean // For post-increment
) extends Instruction

private def validateRegisterSize(reg: Register, size: StoreSize): Unit = {
  size match {
    case ByteSize | HalfSize | WordSize =>
      require(
        reg.toString.startsWith(BIT_REG_PREFIX_32), 
        s"StoreInstr($size) requires a W register, but got ${reg}"
      )
    case DoubleSize =>
      require(
        reg.toString.startsWith(BIT_REG_PREFIX_64), 
        s"StoreInstr($size) requires an X register, but got ${reg}"
      )
  }
}

private def validateMemoryOperand(address: MemoryOperand, unscaled: Boolean, size: StoreSize): Unit = {


  // Get the size of the operation in bytes
  val sizeInBytes = size.bytes

  address match {
    // Case 1: Unscaled immediate offset (STUR/STURB/STURH)
    // These instructions allow a small immediate offset in the range [-256..255]
    case ImmOffset(base, offset) if unscaled =>
      require(
        offset >= MIN_UNSCALED_OFFSET && offset <= MAX_UNSCALED_OFFSET,
        s"StoreInstr: unscaled offset $offset out of range [$MIN_UNSCALED_OFFSET..$MAX_UNSCALED_OFFSET]"
      )

    // Case 2: Register offset with optional shift (STR Wn, [Xm, Xk, LSL #shift])
    // The shift amount is limited based on the data size
    case RegOffset(base, ix, shift) =>
      // Maximum allowed shift depends on operation size:
      // - Byte: no shift allowed (LSL #0 only)
      // - Halfword: can shift by 0 or 1 (multiply by 1 or 2)
      // - Word: can shift by 0, 1, or 2 (multiply by 1, 2, or 4)
      // - Doubleword: can shift by 0, 1, 2, or 3 (multiply by 1, 2, 4, or 8)
      val maxShift = (math.log(sizeInBytes) / math.log(2)).toInt
      
      require(
        shift >= 0 && shift <= maxShift,
        s"StoreInstr: shift $shift out of range [0..$maxShift] for $size operations"
      )

    // Case 3: Scaled immediate offset (STR/STRB/STRH)
    // These instructions allow larger offsets but with restrictions:
    // 1. The offset must be within range [0..4095*size]
    // 2. The offset must be a multiple of the data size
    case ImmOffset(base, offset) if !unscaled =>
      val maxOffset = MAX_SCALED_IMM_MULTIPLIER * sizeInBytes
      
      require(
        offset >= 0 && offset <= maxOffset,
        s"StoreInstr: scaled imm offset $offset out of range [0..$maxOffset]"
      )
      
      require(
        offset % sizeInBytes == 0,
        s"StoreInstr: scaled imm offset $offset must be a multiple of $sizeInBytes"
      )
    case _ =>
        throw new IllegalArgumentException(s"Unsupported memory operand: $address")
  }
}



sealed trait Operand
case class ImmediateValue(value: Int) extends Operand
case class RegisterOperand(reg: Register) extends Operand
case class LabelOperand(label: String) extends Operand
// MOV

// Move32 or 64 is determined by the size of the DESTINATION register
case class Move(dest: Register, src: Operand) extends Instruction
case class Movz(dest: Register, src: Operand) extends Instruction
case class Movk(dest: Register, src: Operand, lsl: Integer) extends Instruction
object Move {
  def apply(destReg: Register, src: Operand): Instruction = {
    src match {
      case RegisterOperand(srcReg) => {
        // If the two registers are not of the same type (i.e. one of them is 32-bit) cast them to 32-bit
        if (is32Bit(destReg) != is32Bit(srcReg)) {
          new Move(get32BitRegister(destReg), RegisterOperand(get32BitRegister(srcReg)))
        } else {
          new Move(destReg, src)
        }
      }
      case ImmediateValue(value) => 
        // Simple architecture-specific check: ARM64 MOV can only handle 16-bit immediates directly
        if (value >= -MAX_16BIT_IMMEDIATE && value <= MAX_16BIT_IMMEDIATE) {
          new Movz(destReg, ImmediateValue(value))
        } else {
          // If the immediate is too large, split it into 16-bit chunks
          val chunks = splitImmediate(value)
          val moves = chunks.zipWithIndex.map { case (chunk, i) =>
            new Movk(destReg, ImmediateValue(chunk), i * 16)
          }
          moves.head // Assuming you want to return the first Movk instruction
        }
      case _ => new Move(destReg, src)
    }
  }
}

def splitImmediate(value: Int): List[Int] = {
  val mask = 0xFFFF
  val chunks = List.tabulate(4)(i => (value >> (i * 16)) & mask)
  chunks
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
case class NullErr() extends Instruction
case class PairFree() extends Instruction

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


enum Condition extends Operand:
  case eq, ne, cs, cc, mi, pl, vs, vc, hi, ls, ge, lt, gt, le

case class Comment(comment: String) extends Instruction


// Jamie also talked about how our Instructions should ensure that 
// the operands theyre given are valid, for eg
// Mov only allows 12 bit immediates, so we should check that instead of 
// allowing the program to fault at assembly
// Im not sure how important this whole thing is but can do if theres time