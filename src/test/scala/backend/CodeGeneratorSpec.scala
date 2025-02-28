package wacc.backend

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import wacc._
import wacc.backend.codegen.{CodeGenerator, GeneratorState}
import wacc.{Move, StorePair, LoadPair, Label, InstructionFormatter}

class CodeGeneratorSpec extends AnyFlatSpec with Matchers {
  
  "GeneratorState" should "track registers correctly" in {
    val state = new GeneratorState()
    
    // Test register allocation
    val reg1 = state.registerAllocator.allocateRegisterForVariable("test1", SynInt)
    val reg2 = state.registerAllocator.allocateRegisterForVariable("test2", SynInt)
    reg1.should(not(be(reg2)))
    
    // Test register tracking
    val usedRegs = state.registerAllocator.getUsedRegisters()
    usedRegs.should(contain(reg1))
    usedRegs.should(contain(reg2))
  }

  it should "manage labels correctly" in {
    val state = new GeneratorState()
    
    val label1 = state.nextLabel()
    val label2 = state.nextLabel()
    
    label1.should(not(be(label2)))
    label1.should(startWith(".L"))
    label2.should(startWith(".L"))
  }

  it should "track configuration flags" in {
    val state = new GeneratorState()
    
    state.config.isRead.should(be(false))
    state.config.isPrint.should(be(false))
    state.config.isPrintLn.should(be(false))
    state.config.overflowCheck.should(be(false))
    state.config.malloc.should(be(false))
  }

  "CodeGenerator" should "generate program correctly" in {
    val program = Program(List(), Skip())
    val instrs = CodeGenerator.generate(program)
    
    instrs.nonEmpty.should(be(true))
    instrs.exists(_.isInstanceOf[StorePair]).should(be(true))
    instrs.exists(_.isInstanceOf[LoadPair]).should(be(true))
  }

  it should "handle data section" in {
    val state = new GeneratorState()
    state.data.append("Hello, World!")
    
    val formatted = InstructionFormatter.formatData(state.data.toList)
    formatted.should(include(".word 13"))
    formatted.should(include(".asciz \"Hello, World!\""))
  }

  it should "generate function definitions" in {
    val returnStmt = Return(IntLiter(42), Position(0, 0))
    val function = Function(SynInt, "test", List(), (None, returnStmt))
    val program = Program(List(function), Skip())
    val instrs = CodeGenerator.generate(program)
    
    instrs.exists(_.isInstanceOf[Label]).should(be(true))
    instrs.exists(_.isInstanceOf[StorePair]).should(be(true))
    instrs.exists(_.isInstanceOf[Move]).should(be(true))
  }
} 