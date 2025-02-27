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
    var strArrLoad: Boolean = false
)

// State management for code generation
class GeneratorState {
    val instructions = mutable.ListBuffer[Instruction]()
    val globalInstructions = mutable.ListBuffer[Instruction]()
    val data = mutable.ListBuffer[String]()
    val printTypes = mutable.Set[SemType]()
    val readTypes = mutable.Set[SynType]()
    val functions = mutable.Map[String, mutable.ListBuffer[Instruction]]()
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
} 