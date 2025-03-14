package wacc.backend.codegen

import wacc._

object CodeGenerator {
    def generate(program: Program): List[Instruction] = {
        val state = new GeneratorState()
        generateProgram(program, state)
        state.globalInstructions.toList
    }

    private def generateProgram(program: Program, state: GeneratorState): Unit = {
        StatementGenerator.generateStatement(program.stmt, state)
        // Main function
        generateMain(state)
        // Other functions
        generateFunctionDefinitions(state)
        // Support functions
        generateRuntimeSupport(state)
    }

    private def generateMain(state: GeneratorState): Unit = {
        var instrs = state.instructions.toList
        if (GlobalConfig.isGraphColoured) {
            instrs = Optimiser.optimise(state.instructions.toList)
        }
        generateInitialMainProgramStructure(state)
        state.globalInstructions ++= instrs
        generateExitMainProgramStructure(state)
    }

    private def generateInitialMainProgramStructure(state: GeneratorState): Unit = {
        state.globalInstructions.clear()
        
        // Get list of used registers that need to be saved
        val usedRegisters = state.registerAllocator.getUsedRegisters()

        if (GlobalConfig.architecture == RISCV64) {
            state.globalInstructions += RiscOption("norelax")
        }

        // Generate basic structure
        state.globalInstructions ++= List(
            DataSection(state.data.toList),
            Align(4),
            TextSection(),
            Global("main"),
            Label("main"),
            StorePair(FP, LR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false)
        )

        // Save all used callee-saved registers
        if (GlobalConfig.isGraphColoured) 
            state.generateOptimisedRegisterPairLoadStore(usedRegisters, isStore = true, state, global = true)
        else
            state.generateRegisterPairLoadStore(usedRegisters, isStore = true, state, global = true)

        // Set up frame pointer
        state.globalInstructions ++= List(
            Move(WordSize, FP, RegisterOperand(SP))
        )
    }

    private def generateExitMainProgramStructure(state: GeneratorState): Unit = {        
        // Get list of used registers that need to be saved
        val usedRegisters = state.registerAllocator.getUsedRegisters()

        // Reset result register
        state.globalInstructions += Move(DoubleSize, X0, ImmediateValue(0))

        // Remove callee saved registers IN REVERSE ORDER
        if (GlobalConfig.isGraphColoured) 
            state.generateOptimisedRegisterPairLoadStore(usedRegisters.reverse, isStore = false, state, global = true)
        else
            state.generateRegisterPairLoadStore(usedRegisters.reverse, isStore = false, state, global = true)
        
        // Stack frame cleanup and return
        GlobalConfig.architecture match
            case ARM64 => 
                state.globalInstructions ++= List(
                    LoadPair(FP, LR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true),
                    ReturnInstr()
                )
            case RISCV64 =>
                state.globalInstructions ++= List(
                    LoadPair(FP, LR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true),
                    BranchLink(LabelOperand("exit")), // This is needed for `spike` to exit the program cleanly.
                    ReturnInstr()                     // Finding out whether this is necessary for RISC-V programs in general
                                                      // is left as an exercise to the reader.
                )
    }

    private def generateFunctionDefinitions(state: GeneratorState): Unit = {
        state.functions.foreach { case (name, (funcInstrs)) =>
            state.functionToId += (name -> state.globalInstructions.length)
            state.globalInstructions ++= List(
                Label(s"wacc_$name"),
                StorePair(FP, LR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false),
                Move(WordSize, FP, RegisterOperand(SP))
            )
            state.globalInstructions ++= funcInstrs.toList
            state.globalInstructions ++= List(
                Comment("\'ere be dragons: this is 100% dead code, functions always end in returns!")
            )
        }
    }

    private def generateRuntimeSupport(state: GeneratorState): Unit = {
        if (state.config.freePair) {
            state.globalInstructions ++= List(PairFree())
            state.config.errNull = true
        }
        if (state.config.errNull) {
            state.globalInstructions ++= List(NullErr())
            state.printTypes += StringType
            state.config.isPrint = true
        }
        if (state.config.overflowCheck) {
            state.globalInstructions ++= List(Overflow())
            state.printTypes += StringType
            state.config.isPrint = true
        }

        if (state.config.isRead) {
            state.globalInstructions ++= List(ReadFunction(state.readTypes.toList))
        }
        if (state.config.divZero) {
            state.globalInstructions ++= List(DivZeroError())
            state.printTypes += StringType
            state.config.isPrint = true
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
            state.globalInstructions += IntArrStore()
        }
        if (state.config.charBoolArrStore) {
            state.globalInstructions += CharBoolArrStore()
        }
        if (state.config.strArrStore) {
            state.globalInstructions += StrArrStore()
        }
        if (state.config.intArrLoad) {
            state.globalInstructions += IntArrLoad()
        }
        if (state.config.charBoolArrLoad) {
            state.globalInstructions += CharBoolArrLoad()
        }
        if (state.config.strArrLoad) {
            state.globalInstructions += StrArrLoad()
        }
    }
} 