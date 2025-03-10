package wacc.backend.codegen

import wacc._
import scala.collection.mutable
object StatementGenerator {
    def generateStatement(stmt: Stmt, state: GeneratorState): Unit = stmt match {
        case Skip() => // Do nothing
        case Create(valType, name, rval, _) => 
            // generate code for right-hand value
            generateRValue(rval, state)// result will be in W0/X0
            // allocate register for the variable
            val reg = state.registerAllocator.allocateRegisterForVariable(name, valType)
            // move the result register to allocated register
            valType match {
                case SynString => 
                    state.addInstruction(Move(DoubleSize, state.get64BitRegister(reg), RegisterOperand(X8)))
                case SynArray(_) => 
                    state.addInstruction(Move(DoubleSize, state.get64BitRegister(reg), RegisterOperand(X8)))
                case SynPair(_, _) => 
                    state.addInstruction(Move(DoubleSize, state.get64BitRegister(reg), RegisterOperand(X8)))
                case _ =>
                    state.addInstruction(Move(WordSize, reg, RegisterOperand(W8)))
            }

        case Assign(lhs: LValue, rhs: RValue, _) => 
            val ((valType, reg), offset) = identifyLValue(lhs, state)
            val fromReg = generateRValue(rhs, state)
            state.addInstruction(Comment(s"Assigning $rhs to $lhs"))
            lhs match {
                case IdentL(name, _) => // Do nothing??
                case ArrayElemL(array, indices, _) => // Do nothing??
                case PairElem(operator, pair, _) =>
                    var offset = 0
                    operator match {
                        case "fst" => 
                            offset = 0
                        case "snd" => 
                            offset = 8
                        case _ => throw new RuntimeException("Invalid pair operator")   
                    }
                    state.addInstructions(
                        List(
                            StoreInstr(DoubleSize, get64BitRegister(fromReg), ImmOffset(get64BitRegister(reg), offset))
                        )
                    )
            }
            valType match {
                case SynString =>
                    // We are dealing with two addresses, so both registers should be 64-bit.
                    state.addInstruction(Move(DoubleSize, state.get64BitRegister(reg), RegisterOperand(state.get64BitRegister(fromReg))))
                case SynArray(_) =>
                    rhs match {
                        case ExprR(expr) => 
                            state.addInstruction(Move(DoubleSize, X7, RegisterOperand(get64BitRegister(reg))))
                            expr match
                                // Remove duplication then abstract this code to something like
                                // recongiseType
                                // recogniseSize
                                // "_arrStore" + size   
                                case IntLiter(value) => state.addInstruction(BranchLink(LabelOperand("_arrStore4")))
                                case BoolLiter(value) => state.addInstruction(BranchLink(LabelOperand("_arrStore1")))
                                case CharLiter(value) => state.addInstruction(BranchLink(LabelOperand("_arrStore1")))
                                case StrLiter(value) => state.addInstruction(BranchLink(LabelOperand("_arrStore8")))
                                case Ident(name, _) => 
                                    state.registerAllocator.getValTypeAndRegister(name)._1 match
                                        case SynInt => state.addInstruction(BranchLink(LabelOperand("_arrStore4")))
                                        case SynBool => state.addInstruction(BranchLink(LabelOperand("_arrStore1")))
                                        case SynChar => state.addInstruction(BranchLink(LabelOperand("_arrStore1")))
                                        case SynString => state.addInstruction(BranchLink(LabelOperand("_arrStore8")))
                                        case _ => // Hmm not sure, can you have something that is NOT like a[0] = 1/'c'/true/"str"? - Tanish
                                case _ => // Hmm not sure, can you have something that is NOT like a[0] = 1/'c'/true/"str"? - Tanish
                        case ArrayLiterR(elems, _) => 
                            state.addInstruction(Move(DoubleSize, state.get64BitRegister(reg), RegisterOperand(fromReg)))
                        case NewPairR(fst, snd) =>
                        case CallR(func, args, _) =>
                        case PairElem(fst, snd, _) => 
                    }
                case SynPair(_,_) =>
                    // Do nothing???
                case SynPairToken => 
                    // Do nothing???
                case _ =>
                    state.addInstruction(Move(WordSize, reg, RegisterOperand(fromReg)))
            }

        case Read(lval: LValue, _) =>
            state.config.isRead = true
            val ((valType, reg), offset) = identifyLValue(lval, state)
            valType match {
                case SynPair(_, _) => 
                    LoadInstr(DoubleSize, X8, ImmOffset(get64BitRegister(reg), offset))
                case _ => // Do nothing
            }
            state.addInstruction(Move(WordSize, W0, RegisterOperand(reg)))
            addReadType(valType, state)
            state.addInstruction(Move(WordSize, reg, RegisterOperand(W0)))

        case Free(expr, _) =>
            state.config.malloc = true
            val reg = get64BitRegister(ExpressionGenerator.generateExpression(expr, state))
            val valType = state.registerAllocator.getValTypeFromRegister(get32BitRegister(reg))
            valType match {
                case SynArray(elem) => 
                    state.addInstructions(List(
                        Comment("array pointers are shifted forward by 4 bytes, so correct it back to original pointer before free"),
                        SubInstr(DoubleSize, X8, reg, ImmediateValue(4)),
                        StorePair(X8, XZR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false),
                        LoadPair(X8, XZR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true),
                        Move(DoubleSize, X0, RegisterOperand(X8)),
                        BranchLink(LabelOperand("free"))
                    ))
                case SynPair(_, _) => 
                    state.config.freePair = true
                    state.addInstructions(List(
                        Move(DoubleSize, X0, RegisterOperand(get64BitRegister(reg))),
                        Comment("statement primitives do not return results (but will clobber r0/rax)"),
                        BranchLink(LabelOperand("_freepair"))
                    ))
                case _ => throw RuntimeException("Invalid free type")
            }

        case Return(expr, _) =>
            val reg = ExpressionGenerator.generateExpression(expr, state)
            state.addInstructions(List(
                Move(WordSize, W0, RegisterOperand(reg)),
                Comment("reset the stack pointer, undoing any pushes: this is often unnecessary, but is cheap"),
                Move(WordSize, SP, RegisterOperand(FP)),
                LoadPair(FP, LR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true),
                ReturnInstr()
            ))

        case Exit(expr, _) =>
            ExpressionGenerator.generateExpression(expr, state)
            state.addInstruction(BranchLink(LabelOperand("exit")))

        case Print(expr) =>
            state.config.isPrint = true 
            if (state.config.inFunction) {
                state.addInstruction(Comment("Entering print statement in Function"))
                state.generateRegisterPairLoadStore(state.registerAllocator.getUsedParamaterRegisters(), isStore = true, state, global = false)
                state.addInstructions(
                    List(
                        Comment("Set up X16 as a temporary second base pointer for the caller saved things"),
                        Move(DoubleSize, X16, RegisterOperand(SP)),
                    )
                )
            }
            ExpressionGenerator.generateExpression(expr, state)
            addPrintType(expr, state)
            if (state.config.inFunction) {
                state.addInstruction(Comment("Exiting print statement in Function"))
                state.generateRegisterPairLoadStore(state.registerAllocator.getUsedParamaterRegisters(), isStore = false, state, global = false)
            }

        case Println(expr) =>
            state.config.isPrintLn = true
            if (state.config.inFunction) {
                state.generateRegisterPairLoadStore(state.registerAllocator.getUsedParamaterRegisters(), isStore = true, state, global = false)
                state.addInstructions(
                    List(
                        Comment("Set up X16 as a temporary second base pointer for the caller saved things"),
                        Move(DoubleSize, X16, RegisterOperand(SP)),
                    )
                )
            }
            ExpressionGenerator.generateExpression(expr, state)
            addPrintType(expr, state)
            state.addInstruction(BranchLink(LabelOperand("_println")))
            if (state.config.inFunction) {
                state.generateRegisterPairLoadStore(state.registerAllocator.getUsedParamaterRegisters(), isStore = false, state, global = false)
            }

        case If(cond, thenStmt: Stmt, elseStmt: Stmt, _) =>
            val condReg = ExpressionGenerator.generateExpression(cond, state)
            val elseLabel = state.nextLabel()
            val endLabel = state.nextLabel()
            
            state.addInstructions(List(
                Move(WordSize, condReg, RegisterOperand(W8)),
                Compare(WordSize, W8, ImmediateValue(0)),
                BranchConditional(Condition.eq, LabelOperand(elseLabel))
            ))
            generateStatement(thenStmt, state)
            state.addInstructions(List(
                Branch(LabelOperand(endLabel)),
                Label(elseLabel)
            ))
            generateStatement(elseStmt, state)
            state.addInstruction(Label(endLabel))

        case While(cond, body: Stmt, _) =>
            val condLabel = state.nextLabel()
            val bodyLabel = state.nextLabel()
            state.addInstruction(Branch(LabelOperand(condLabel)))

            // Generate while body
            state.addInstruction(Label(bodyLabel))
            generateStatement(body, state)
            
            // Generate while condition
            state.addInstruction(Label(condLabel))
            val condReg = ExpressionGenerator.generateExpression(cond, state)
            state.addInstructions(List(
                Move(WordSize, W8, RegisterOperand(condReg)),
                Compare(WordSize, W8, ImmediateValue(1)),
                BranchConditional(Condition.eq, LabelOperand(bodyLabel))
            ))

        case Sequence(stmt1: Stmt, stmt2: Stmt) =>
            generateStatement(stmt1, state)
            generateStatement(stmt2, state)

        case Function(typex, name, params, body) =>
            // Save current state
            val prevInstructions = state.instructions
            state.instructions.clear()
            state.config.inFunction = true
            
            // Set up function parameters
            state.registerAllocator.mapFunctionParametersToRegisters(params)
            
            // Generate function body
            body._1.foreach { case stmt =>
                state.generateRegisterPairLoadStore(state.registerAllocator.getUsedParamaterRegisters(), isStore = true, state, global = false)
                state.addInstructions(
                    List(
                        Comment("Set up X16 as a temporary second base pointer for the caller saved things"),
                        Move(DoubleSize, X16, RegisterOperand(SP)),
                    )
                )
                generateStatement(stmt, state)
                state.generateRegisterPairLoadStore(state.registerAllocator.getUsedParamaterRegisters(), isStore = false, state, global = false)
            }


            // Return statement
            generateStatement(body._2, state)  
            
            // Clearing function parameters upon function exit
            state.registerAllocator.deleteParamMappingsOnFunctionExit()

            // Store function instructions and restore state
            val functionInstructions = mutable.ListBuffer[Instruction]()
            functionInstructions ++= state.instructions
            state.functions += (name -> (functionInstructions))
            state.instructions.clear()
            state.instructions ++= prevInstructions
            state.config.inFunction = false

        case Block(stmt: Stmt) =>
            generateStatement(stmt, state)
    }

    private def identifyLValue(lval: LValue, state: GeneratorState): ((SynType, Register), Int) = lval match {
        case IdentL(name, _) => (state.registerAllocator.getValTypeAndRegister(name), 0)
        case ArrayElemL(name, index, _) => 
            state.config.outOfBounds = true
            val (valType, reg) = state.registerAllocator.getValTypeAndRegister(name)
            val elem = valType match {
                case SynArray(elem) => elem
                // unreachable case below
                case _ => throw new RuntimeException("Not an array")
            } 
            elem match
                case SynInt => state.config.intArrStore = true
                case SynBool => state.config.charBoolArrStore = true
                case SynChar => state.config.charBoolArrStore = true
                case SynString => state.config.strArrStore = true
                case _ => // unreachable case; do nothing
            // this is wrong/hacky, but i need to see why index is a list..? - Tanish
            val indexReg = ExpressionGenerator.generateExpression(index.head, state)
            state.addInstruction(Move(WordSize, W17, RegisterOperand(indexReg)))
            ((valType, reg), 0)
        case PairElem(operator, pair, _) => 
            val ((valType, reg), _) = identifyLValue(pair, state)
            var offset: Int = 0
            operator match {
                case "fst" => 
                    offset = 0
                case "snd" => 
                    offset = 8
                case _ => throw new RuntimeException("Invalid pair operator")
            }
            state.config.errNull = true
            state.addInstructions(
                List(
                    Compare(DoubleSize, get64BitRegister(reg), ImmediateValue(0)),
                    BranchConditional(Condition.eq, LabelOperand("_errNull"))
                )
            )
            ((valType, reg), offset)
    }

    private def addIndividualPrintType(state: GeneratorState, typ: SemType, printStr: String): Unit = {
        state.printTypes += typ
        state.addInstruction(BranchLink(LabelOperand(printStr)))
    }

    private def addPrintType(expr: Expr, state: GeneratorState): Unit = expr match {
        case IntLiter(_) => addIndividualPrintType(state, IntType, "_printi")
        case BoolLiter(_) => addIndividualPrintType(state, BoolType, "_printb")
        case CharLiter(_) => addIndividualPrintType(state, CharType, "_printc")
        case StrLiter(_) => addIndividualPrintType(state, StringType, "_prints")
        case Add(_, _, _) => addIndividualPrintType(state, IntType, "_printi")
        case Sub(_, _, _) => addIndividualPrintType(state, IntType, "_printi")
        case Mul(_, _, _) => addIndividualPrintType(state, IntType, "_printi")
        case Div(_, _, _) => addIndividualPrintType(state, IntType, "_printi")
        case Mod(_, _, _) => addIndividualPrintType(state, IntType, "_printi")
        case GT(_, _, _) => addIndividualPrintType(state, BoolType, "_printb")
        case GTE(_, _, _) => addIndividualPrintType(state, BoolType, "_printb")
        case LT(_, _, _) => addIndividualPrintType(state, BoolType, "_printb")
        case LTE(_, _, _) => addIndividualPrintType(state, BoolType, "_printb")
        case EQ(_, _, _) => addIndividualPrintType(state, BoolType, "_printb")
        case NEQ(_, _, _) => addIndividualPrintType(state, BoolType, "_printb")
        case And(_, _, _) => addIndividualPrintType(state, BoolType, "_printb")
        case Or(_, _, _) => addIndividualPrintType(state, BoolType, "_printb")
        case Not(_, _) => addIndividualPrintType(state, BoolType, "_printb")
        case Neg(_, _) => addIndividualPrintType(state, IntType, "_printi")
        case Len(_, _) => addIndividualPrintType(state, IntType, "_printi")
        case Ord(_, _) => addIndividualPrintType(state, IntType, "_printi")
        case Chr(_, _) => addIndividualPrintType(state, CharType, "_printc")
        case ArrayElem(ident, _, _) =>
            val (valType, _) = state.registerAllocator.variableMap(ident)
            val elem = valType match {
                case SynArray(elem) => elem
                case _ => throw new RuntimeException("Not an array")
            }
            addSynPrintType(state, elem)
        case Ident(name, _) => 
            val (valType, _) = state.registerAllocator.getValTypeAndRegister(name)
            valType match {
                case SynInt => addIndividualPrintType(state, IntType, "_printi")
                case SynBool => addIndividualPrintType(state, BoolType, "_printb")
                case SynChar => addIndividualPrintType(state, CharType, "_printc")
                case SynString => addIndividualPrintType(state, StringType, "_prints")
                case SynArray(elem) => elem match {
                    case SynChar => addIndividualPrintType(state, StringType, "_prints")
                    case _ => addIndividualPrintType(state, PairType(UnknownType, UnknownType), "_printp")
                }   
                case SynPair(a, b) => 
                    addSynPrintType(state, a)
                    addSynPrintType(state, b)
                    addIndividualPrintType(state, PairType(UnknownType, UnknownType), "_printp")
                case SynPairToken => //addIndividualPrintType(state, PairType(UnknownType, UnknownType), "_printp") 
            }
        case PairLiter(value) =>  addIndividualPrintType(state, PairType(UnknownType, UnknownType), "_printp") 
    }

    private def addSynPrintType(state: GeneratorState, typ: SynType): Unit = typ match {
        case SynInt => addIndividualPrintType(state, IntType, "_printi")
        case SynBool => addIndividualPrintType(state, BoolType, "_printb")
        case SynChar => addIndividualPrintType(state, CharType, "_printc")
        case SynString => addIndividualPrintType(state, StringType, "_prints")
        case SynArray(innerType) => addSynPrintType(state, innerType)
        case SynPair(_, _) =>  // Haven't implemented pairs yet
        case SynPairToken => // Haven't implemented pairs yet
    }

    private def addReadType(valType: SynType, state: GeneratorState): Unit = {
        state.readTypes += valType
        valType match {
            case SynInt => state.addInstruction(BranchLink(LabelOperand("_readi")))
            case SynChar => state.addInstruction(BranchLink(LabelOperand("_readc")))
            case SynPair(_, _) => state.addInstruction(BranchLink(LabelOperand("_readi")))
            case _ => // Read only supports int and char and print too
        }
    }

    private def generateRValue(rvalue: RValue, state: GeneratorState): Register = rvalue match {
        case ExprR(expr) => ExpressionGenerator.generateExpression(expr, state)
        case ArrayLiterR(elems, _) => 
            state.config.malloc = true
            state.config.isPrint = true
            state.printTypes += StringType
            val length = elems.length
            val (elemSize, storeSize) = elems.headOption match {
                case Some(value) => value match {
                    case IntLiter(_) => (4, WordSize)
                    case CharLiter(_) => (1, ByteSize)
                    case BoolLiter(_) => (1, ByteSize)
                    case StrLiter(_) => (4, WordSize)
                    case _ => (0, WordSize) // Default case
                }
                case None => (0, WordSize) // Default case for empty array
            }
            state.addInstructions(List(
                Comment(s"${length} element array"),
                Move(WordSize, W0, ImmediateValue((length * elemSize) + 4)),
                BranchLink(LabelOperand("_malloc")),
                Move(DoubleSize, X16, RegisterOperand(X0)),
                Comment("array pointers are shifted forwards by 4 bytes (to account for size)"),
                AddInstr(DoubleSize, X16, X16, ImmediateValue(4)),
                Move(WordSize, W8, ImmediateValue(length)),
                //stur w8, [x16, #-4] - CHECK THIS
                StoreInstr(WordSize, W8, ImmOffset(X16, -4), unscaled = true)
            ))
            for ((elem, i) <- elems.zipWithIndex) {
                val reg = ExpressionGenerator.generateExpression(elem, state)
                state.addInstructions(List(
                    Move(WordSize, W8, RegisterOperand(reg)),
                    StoreInstr(storeSize, W8, ImmOffset(X16, i * elemSize))
                ))
            }
            state.addInstruction(Move(DoubleSize, X8, RegisterOperand(X16)))
            X8
        case NewPairR(fst, snd) => 
            state.config.malloc = true
            state.config.isPrint = true
            state.printTypes += StringType
            state.addInstructions(
                List(
                    Move(WordSize, W0, ImmediateValue(STACK_ALIGNMENT)),
                    BranchLink(LabelOperand("_malloc")),
                    Move(DoubleSize, X16, RegisterOperand(X0)),
                    )
                    
                )
                val reg1 = ExpressionGenerator.generateExpression(fst, state)
                state.addInstructions(
                    List(
                        Move(WordSize, W8, RegisterOperand(reg1)),
                        StoreInstr(DoubleSize, X8, ImmOffset(X16, 0))
                    )
                )
                val reg2 = ExpressionGenerator.generateExpression(snd, state)
                state.addInstructions(
                    List(
                        Move(WordSize, W8, RegisterOperand(reg2)),
                        StoreInstr(DoubleSize, X8, ImmOffset(X16, 8)),
                        Move(DoubleSize, X8, RegisterOperand(X16))
                    )
                )
            X8
        case PairElem(operator, pair, _) => 
            val reg = identifyLValue(pair, state)._1._2
            var offset: Int = 0
            operator match {
                case "fst" => 
                    offset = 0
                case "snd" => 
                    offset = 8
                case _ => throw new RuntimeException("Invalid pair operator")
            }
            state.config.errNull = true
            state.addInstructions(
                List(
                    Compare(WordSize, reg, ImmediateValue(0)),
                    BranchConditional(Condition.eq, LabelOperand("_errNull")),
                    LoadInstr(DoubleSize, X8, ImmOffset(get64BitRegister(reg), offset), unscaled = true)
                )
            )
            W8
        case CallR(funcName, args, _) => 
            args.foreach { arg =>
                val inReg = ExpressionGenerator.generateExpression(arg, state)
                val toReg = state.registerAllocator.allocateParameterRegister()

                state.addInstruction(Move(WordSize, toReg, RegisterOperand(inReg)))
                // if (arg == args.head) {
                //     state.addInstructions(
                //         List(
                //             Move(W9, RegisterOperand(inReg)),
                //             StorePair(X9, XZR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false)
                //         )
                //     )
                // }
            }
            // if (args != Nil) {
            //     state.addInstructions(
            //         List(
            //             Move(W9, RegisterOperand(X9)),
            //             StorePair(X9, XZR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false)
            //         )
            //     )
            // }
            state.addInstructions(List(
                BranchLink(LabelOperand(s"wacc_$funcName")),
                Move(WordSize, W16, RegisterOperand(W0)),
                Move(WordSize, W0, RegisterOperand(W16))
            ))
            state.registerAllocator.deleteParamMappingsOnFunctionExit()
            W8
    }
} 