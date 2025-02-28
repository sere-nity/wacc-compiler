package wacc.backend

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import wacc._
import wacc.backend.codegen.GeneratorState
import wacc.{W0, W1, W2, W3, W4, W5, W6, W7, W19, W20, W21, W22, W23, W24, W25, W26, W27, W28, X0, X1}
import wacc.{is32Bit, get64BitRegister, get32BitRegister}

class RegisterSpec extends AnyFlatSpec with Matchers {
  "Register" should "identify 32-bit registers correctly" in {
    is32Bit(W0).should(be(true))
    is32Bit(W1).should(be(true))
    is32Bit(X0).should(be(false))
    is32Bit(X1).should(be(false))
  }

  it should "map 32-bit registers to 64-bit registers correctly" in {
    get64BitRegister(W0).should(be(X0))
    get64BitRegister(W1).should(be(X1))
    get64BitRegister(X0).should(be(X0))
    get64BitRegister(X1).should(be(X1))
  }

  it should "map 64-bit registers to 32-bit registers correctly" in {
    get32BitRegister(X0).should(be(W0))
    get32BitRegister(X1).should(be(W1))
    get32BitRegister(W0).should(be(W0))
    get32BitRegister(W1).should(be(W1))
  }

  "RegisterAllocator" should "allocate different registers" in {
    val state = new GeneratorState()
    val reg1 = state.registerAllocator.allocateRegisterForVariable("test1", SynInt)
    val reg2 = state.registerAllocator.allocateRegisterForVariable("test2", SynInt)
    reg1.should(not(be(reg2)))
    reg1.should((be(W19) or be(W20) or be(W21) or be(W22) or be(W23) or 
      be(W24) or be(W25) or be(W26) or be(W27) or be(W28)))
    reg2.should((be(W19) or be(W20) or be(W21) or be(W22) or be(W23) or 
      be(W24) or be(W25) or be(W26) or be(W27) or be(W28)))
  }

  it should "allocate parameter registers correctly" in {
    val state = new GeneratorState()
    val param = Param(SynInt, "test")
    state.registerAllocator.mapFunctionParametersToRegisters(List(param))
    val (_, reg) = state.registerAllocator.getValTypeAndRegister("test")
    reg.should((be(W1) or be(W2) or be(W3) or be(W4) or be(W5) or be(W6) or be(W7)))
  }

  it should "track used registers" in {
    val state = new GeneratorState()
    val reg1 = state.registerAllocator.allocateRegisterForVariable("test1", SynInt)
    val reg2 = state.registerAllocator.allocateRegisterForVariable("test2", SynInt)
    val usedRegs = state.registerAllocator.getUsedRegisters()
    usedRegs.should(contain(reg1))
    usedRegs.should(contain(reg2))
  }

  it should "track used parameter registers" in {
    val state = new GeneratorState()
    val param = Param(SynInt, "test")
    state.registerAllocator.mapFunctionParametersToRegisters(List(param))
    val (_, reg) = state.registerAllocator.getValTypeAndRegister("test")
    val usedParamRegs = state.registerAllocator.getUsedParamaterRegisters()
    usedParamRegs.should(contain(reg))
  }
} 