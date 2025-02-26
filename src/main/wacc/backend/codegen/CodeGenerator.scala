package wacc.backend.codegen

import scala.collection.mutable
import wacc._

object CodeGenerator {
    def generate(program: Program): List[Instruction] = {
        val state = new GeneratorState()
        generateProgram(program, state)
        state.globalInstructions.toList
    }

    private def generateProgram(program: Program, state: GeneratorState): Unit = {
        StatementGenerator.generateStatement(program.stmt, state)
        generateInitialMainProgramStructure(state)
        state.globalInstructions ++= state.instructions.toList
        generateFunctionDefinitions(state)
        generateExitMainProgramStructure(state)
        generateRuntimeSupport(state)
    }

    private def generateInitialMainProgramStructure(state: GeneratorState): Unit = {
        state.globalInstructions.clear()
        
        // Get list of used registers that need to be saved
        val usedRegisters = state.registerAllocator.getUsedRegisters()

        // Generate basic structure
        state.globalInstructions ++= List(
            DataSection(state.data.toList),
            Align(4),
            TextSection(),
            Global("main"),
            Label("main"),
            StorePair(FP, LR, SP, -16, writeBack = true, postIncrement = false)
        )

        // Save all used callee-saved registers
        generateRegisterPairLoadStore(usedRegisters, isStore = true, state)

        // Set up frame pointer
        state.globalInstructions ++= List(
            Move(FP, RegisterOperand(SP))
        )
    }

    private def generateExitMainProgramStructure(state: GeneratorState): Unit = {        
        // Get list of used registers that need to be saved
        val usedRegisters = state.registerAllocator.getUsedRegisters()

        // Reset result register
        state.globalInstructions += Move(X0, ImmediateValue(0))

        // Remove callee saved registers IN REVERSE ORDER
        generateRegisterPairLoadStore(usedRegisters.reverse, isStore = false, state)

        // Stack frame cleanup and return
        state.globalInstructions ++= List(
            LoadPair(FP, LR, SP, 16, writeBack = false, postIncrement = true),
            ReturnInstr()
        )
    }

    private def generateFunctionDefinitions(state: GeneratorState): Unit = {
        state.functions.foreach { case (name, instrs) =>
            state.globalInstructions ++= List(
                Label(s"wacc_$name"),
                StorePair(FP, LR, SP, -16, writeBack = true, postIncrement = false),
                Move(FP, RegisterOperand(SP))
            )
            state.globalInstructions ++= instrs.toList
            state.globalInstructions ++= List(
                Comment("Function return cleanup")
            )
        }
    }

    private def generateRuntimeSupport(state: GeneratorState): Unit = {
        if (state.config.overflowCheck) {
            state.globalInstructions ++= List(Overflow())
            state.printTypes += StringType
            state.config = state.config.copy(isPrint = true)
        }

        if (state.config.isRead) {
            state.globalInstructions ++= List(ReadFunction(state.readTypes.toList))
        }
        if (state.config.divZero) {
            state.globalInstructions ++= List(DivZeroError())
            state.printTypes += StringType
            state.config = state.config.copy(isPrint = true)
        }
        if (state.config.badChar) {
            state.globalInstructions ++= List(BadChar())
        }
        if (state.config.malloc) {
            state.globalInstructions ++= List(Malloc())
        }
        if (state.config.outOfBounds) {
            state.globalInstructions ++= List(ArrayOutOfBounds())
        }
        
        if (state.config.isPrintLn) {
            state.globalInstructions ++= List(
                PrintFunction(state.printTypes.toList),
                PrintLnFunction()
            )
        } else if (state.config.isPrint) {
            state.globalInstructions ++= List(
                PrintFunction(state.printTypes.toList)
            )
        }
        
        generateArrayOperations(state)
    }

    private def generateArrayOperations(state: GeneratorState): Unit = {
        if (state.config.intArrStore) {
            state.globalInstructions ++= List(IntArrStore())
        }
        if (state.config.charBoolArrStore) {
            state.globalInstructions ++= List(CharBoolArrStore())
        }
        if (state.config.strArrStore) {
            state.globalInstructions ++= List(StrArrStore())
        }
        if (state.config.intArrLoad) {
            state.globalInstructions ++= List(IntArrLoad())
        }
        if (state.config.charBoolArrLoad) {
            state.globalInstructions ++= List(CharBoolArrLoad())
        }
        if (state.config.strArrLoad) {
            state.globalInstructions ++= List(StrArrLoad())
        }
    }

    private def generateRegisterPairLoadStore(registers: List[Register], isStore: Boolean, state: GeneratorState): Unit = {
        // Handle pairs of registers
        registers.grouped(2).toList.foreach { pair =>
            val (reg1, reg2) = pair match {
                case List(r1, r2) => (r1, r2)
                case List(r1) => (r1, XZR)
                case _ => throw new RuntimeException("Invalid register pair")
            }

            if (isStore) {
                // Store pairs with pre-decrement
                state.addGlobalInstruction(StorePair(state.get64BitRegister(reg1), state.get64BitRegister(reg2), SP, -16, writeBack = true, postIncrement = false))
            } else {
                // Load pairs with post-increment
                state.addGlobalInstruction(LoadPair(state.get64BitRegister(reg1), state.get64BitRegister(reg2), SP, 16, writeBack = false, postIncrement = true))
            }
        }
    }
} 