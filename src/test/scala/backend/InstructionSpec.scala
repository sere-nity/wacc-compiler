package wacc.backend

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import wacc._

class InstructionSpec extends AnyFlatSpec with Matchers {
  given GlobalConfig.type = GlobalConfig
  
  "Instruction" should "format MOV instruction correctly" in {
    val mov = Move(WordSize, W0, RegisterOperand(W1))
    InstructionFormatter.formatInstruction(mov).should(be("\tmov w0, w1"))
  }

  it should "format ADD instruction correctly" in {
    val add = AddInstr(WordSize, W0, W1, RegisterOperand(W2))
    InstructionFormatter.formatInstruction(add).should(be("\tadd w0, w1, w2"))
  }

  "Register" should "format registers correctly" in {
    InstructionFormatter.formatReg(W0).should(be("w0"))
    InstructionFormatter.formatReg(X0).should(be("x0"))
    InstructionFormatter.formatReg(SP).should(be("sp"))
    InstructionFormatter.formatReg(LR).should(be("lr"))
  }

  "Operand" should "format operands correctly" in {
    InstructionFormatter.formatOperand(ImmediateValue(42)).should(be("#42"))
    InstructionFormatter.formatOperand(RegisterOperand(W0)).should(be("w0"))
    InstructionFormatter.formatOperand(LabelOperand("test")).should(be("test"))
  }
} 