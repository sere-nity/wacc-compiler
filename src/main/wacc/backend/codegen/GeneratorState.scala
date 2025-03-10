package wacc.backend.codegen

import scala.collection.mutable
import wacc._

// Config for code generation
class Config(
    var isRead: Boolean = false,
    var isPrint: Boolean = false,
    var isPrintLn: Boolean = false,
    var overflowCheck: Boolean = false,
    var badChar: Boolean = false,
    var divZero: Boolean = false,
    var malloc: Boolean = false,
    var outOfBounds: Boolean = false,
    var intArrStore: Boolean = false,
    var charBoolArrStore: Boolean = false,
    var strArrStore: Boolean = false,
    var intArrLoad: Boolean = false,
    var charBoolArrLoad: Boolean = false,
    var strArrLoad: Boolean = false,
    var inFunction: Boolean = false,
    var errNull: Boolean = false,
    var freePair: Boolean = false
)

// State management for code generation
class GeneratorState {
    val instructions = mutable.ListBuffer[Instruction]()
    val globalInstructions = mutable.ListBuffer[Instruction]()
    val data = mutable.ListBuffer[String]()
    val printTypes = mutable.Set[SemType]()
    val readTypes = mutable.Set[SynType]()
    val functions = mutable.Map[String, mutable.ListBuffer[Instruction]]()
    val functionToId = mutable.Map[String, Int]()
    var labels = 0
    var config = Config()
    val registerAllocator = new RegisterAllocator()

    def nextLabel(): String = {
        labels += 1
        s".L${labels-1}"
    }

    def addInstruction(instr: Instruction): Unit = {
        instructions += instr
    }

    def addGlobalInstruction(instr: Instruction): Unit = {
        globalInstructions += instr
    }

    def addInstructions(instrs: List[Instruction]): Unit = {
        instructions ++= instrs
    }

    def get64BitRegister(reg: Register): Register = registersMap.getOrElse(reg, reg)


    def generateRegisterPairLoadStore(registers: List[Register], isStore: Boolean, state: GeneratorState, global: Boolean): Unit = {
        // Handle pairs of registers
        registers.grouped(2).toList.foreach { pair =>
            val (reg1, reg2) = pair match {
                case List(r1, r2) => (r1, r2)
                case List(r1) => (r1, XZR)
                case _ => throw new RuntimeException("Invalid register pair")
            }

            if (isStore & global) {
                // Store pairs with pre-decrement
                state.addGlobalInstruction(StorePair(state.get64BitRegister(reg1), state.get64BitRegister(reg2), SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false))
            } else if (!isStore & global) {
                // Load pairs with post-increment
                state.addGlobalInstruction(LoadPair(state.get64BitRegister(reg1), state.get64BitRegister(reg2), SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true))
            } else if (!isStore & !global) {
                // Load pairs with post-increment
                state.addInstruction(LoadPair(state.get64BitRegister(reg1), state.get64BitRegister(reg2), SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true))
            } else if (isStore & !global) {
                // Store pairs with pre-decrement
                state.addInstruction(StorePair(state.get64BitRegister(reg1), state.get64BitRegister(reg2), SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false))
            }
        }
    }

    def generateOptimisedRegisterPairLoadStore(registers: List[Register], isStore: Boolean, state: GeneratorState, global: Boolean): Unit = {
        val realRegisters = registers.map(temp => GlobalConfig.colouring.get(temp) match {
            case Some(reg) => reg
            case None => throw new RuntimeException("Register not allocated")
        }).distinct
        generateRegisterPairLoadStore(realRegisters, isStore, state, global)
    }
} 