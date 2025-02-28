package wacc.backend.codegen

import wacc._


object ExpressionGenerator {
    private def generateBinaryArithmeticOp(left: Expr, right: Expr, state: GeneratorState, operation: (Register, Register, Operand) => Instruction): Register = {
        state.config.overflowCheck = true
        val reg1 = generateExpression(left, state)
        state.addInstructions(List(
            Move(W9, RegisterOperand(reg1)),
            StorePair(X9, XZR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false)
        ))
        val reg2 = generateExpression(right, state)
        state.addInstructions(List(
            LoadPair(X9, XZR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true),
            operation(W8, W9, RegisterOperand(reg2)),
            BranchConditional(Condition.vs, LabelOperand("_errOverflow")),
            StorePair(X8, XZR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false),
            LoadPair(X8, XZR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true),
            Move(W0, RegisterOperand(W8))
        ))
        W8
    }

    private def generateComparisonOp(left: Expr, right: Expr, state: GeneratorState, condition: Condition): Register = {
        val reg1 = generateExpression(left, state)
        state.addInstructions(List(
            Move(W9, RegisterOperand(reg1)),
            StorePair(X9, XZR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false)
        ))
        val reg2 = generateExpression(right, state)
        state.addInstructions(List(
            LoadPair(X9, XZR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true),
            Compare(W9, RegisterOperand(reg2)),
            CompareSet(W8, condition),
            StorePair(X8, XZR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false),
            LoadPair(X8, XZR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true),
            Move(W0, RegisterOperand(W8))
        ))
        W8
    }

    private def generateDivModOp(left: Expr, right: Expr, state: GeneratorState, divOperation: Boolean = true): Register = {
        state.config.divZero = true
        val reg1 = generateExpression(left, state)
        state.addInstructions(List(
            Move(W9, RegisterOperand(reg1)),
            StorePair(X9, XZR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false)
        ))
        val reg2 = generateExpression(right, state)
        val divInstr = if (divOperation) {
            List(StDiv(W8, RegisterOperand(W9), RegisterOperand(reg2)))
        } else {
            List(
                StDiv(W17, RegisterOperand(W9), RegisterOperand(reg2)),
                MSub(W8, W17, RegisterOperand(reg2), RegisterOperand(W9))
            )
        }
        state.addInstructions(List(
            Compare(reg2, ImmediateValue(0)),
            BranchConditional(Condition.eq, LabelOperand("_errDivZero")),
            LoadPair(X9, XZR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true)
        ) ++ divInstr ++ List(
            StorePair(X8, XZR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false),
            LoadPair(X8, XZR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true),
            Move(W0, RegisterOperand(W8))
        ))
        W8
    }

    private def generateLogicalOp(left: Expr, right: Expr, state: GeneratorState, isAnd: Boolean): Register = {
        val reg1 = generateExpression(left, state)
        state.addInstructions(List(
            Move(W9, RegisterOperand(reg1)),
            StorePair(X9, XZR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false)
        ))
        val reg2 = generateExpression(right, state)
        val label = state.nextLabel()
        state.addInstructions(List(
            Move(reg2, RegisterOperand(W0)),
            LoadPair(X9, XZR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true),
            Compare(W9, ImmediateValue(1)),
            BranchConditional(if (isAnd) Condition.ne else Condition.eq, LabelOperand(label)),
            Compare(reg2, ImmediateValue(1)),
            Label(label),
            CompareSet(W8, Condition.eq),
            StorePair(X8, XZR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false),
            LoadPair(X8, XZR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true),
            Move(W0, RegisterOperand(W8))
        ))
        W8
    }

    def generateExpression(expr: Expr, state: GeneratorState): Register = expr match {
        case IntLiter(v) =>
            // Split larger immediates into smaller moves by taking continually
            // skimming the 16 least significant digits and moving them into
            // the relevant register
            var value = v
            var skim = value % (MAX_16BIT_IMMEDIATE + 1)
            value = value >>> 16 // >>> zeroes the leading digit; >> doesn't
            var timesShifted = 1
            state.addInstruction(Movz(W8, ImmediateValue(skim)))

            // Yes, this construction is a little overkill given that they're all 32-bit registers.
            // This can handle up to 64-bit immediates if that ever becomes necessary.
            while (value != 0) {
                skim = value % (MAX_16BIT_IMMEDIATE + 1)
                value = value >>> 16
                state.addInstruction(Movk(W8, ImmediateValue(skim), 16 * timesShifted))
                timesShifted += 1
            }
            state.addInstruction(Move(W0, RegisterOperand(W8)))
            W8

        case BoolLiter(value) => 
            state.addInstructions(List( 
                Move(W8, ImmediateValue(if (value) 1 else 0)),
                Move(W0, RegisterOperand(W8))
            ))
            W8

        case CharLiter(value) =>
            state.addInstructions(List(
                Move(W8, ImmediateValue(value.toInt)),
                Move(W0, RegisterOperand(W8))
            ))
            W8

        case StrLiter(value) => 
            state.data.append(value)
            val label = s".L.str${state.data.length-1}"
            state.addInstructions(List(
                SetAdrPC(X8, LabelOperand(label)),
                AddInstr(X8, X8, LabelOperand(s":lo12:$label")),
                StorePair(X8, XZR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true),
                Move(X0, RegisterOperand(X8))
            ))
            X8

        case Ident(name, _) =>
            val (valType, reg) = state.registerAllocator.getValTypeAndRegister(name)
            if (valType == SynString || valType == SynArray(SynInt) || valType == SynArray(SynChar) || valType == SynArray(SynBool) || valType == SynArray(SynString)) then {
                state.addInstruction(Move(X0, RegisterOperand(state.get64BitRegister(reg))))
            } else {
                state.addInstruction(Move(W0, RegisterOperand(reg)))
            }
            reg

        case Add(left, right, _) => generateBinaryArithmeticOp(left, right, state, AddS.apply)
        case Sub(left, right, _) => generateBinaryArithmeticOp(left, right, state, SubS.apply)
        case Mul(left, right, _) => 
            state.config.overflowCheck = true
            val reg1 = generateExpression(left, state)
            state.addInstructions(List(
                Move(W9, RegisterOperand(reg1)),
                StorePair(X9, XZR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false)
            ))
            val reg2 = generateExpression(right, state)
            state.addInstructions(List(
                LoadPair(X9, XZR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true),
                SMul(X8, W9, RegisterOperand(reg2)),
                CompareForMul(X8, W8, LabelOperand("sxtw")),
                BranchConditional(Condition.ne, LabelOperand("_errOverflow")),
                StorePair(X8, XZR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            ))
            W8

        case Div(left, right, _) => generateDivModOp(left, right, state)
        case Mod(left, right, _) => generateDivModOp(left, right, state, divOperation = false)

        case GT(left, right, _) => generateComparisonOp(left, right, state, Condition.gt)
        case GTE(left, right, _) => generateComparisonOp(left, right, state, Condition.ge)
        case LT(left, right, _) => generateComparisonOp(left, right, state, Condition.lt)
        case LTE(left, right, _) => generateComparisonOp(left, right, state, Condition.le)
        case EQ(left, right, _) => generateComparisonOp(left, right, state, Condition.eq)
        case NEQ(left, right, _) => generateComparisonOp(left, right, state, Condition.ne)

        case And(left, right, _) => generateLogicalOp(left, right, state, isAnd = true)
        case Or(left, right, _) => generateLogicalOp(left, right, state, isAnd = false)

        case Not(expr, _) => 
            val reg = generateExpression(expr, state)
            state.addInstructions(List(
                Move(reg, RegisterOperand(W0)),
                Compare(reg, ImmediateValue(1)),
                CompareSet(W8, Condition.ne),
                StorePair(X8, XZR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            ))
            W8

        case Neg(expr, _) => 
            state.config.overflowCheck = true
            val reg = generateExpression(expr, state)
            state.addInstructions(List(
                Move(reg, RegisterOperand(W0)),
                NegS(W8, RegisterOperand(reg)),
                BranchConditional(Condition.vs, LabelOperand("_errOverflow")),
                StorePair(X8, XZR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            ))
            W8

        case Len(expr, _) =>
            val arrayReg = state.get64BitRegister(generateExpression(expr, state))
            state.addInstructions(List(
                // We use WordSize (32-bit) because array lengths are integers
                LoadInstr(WordSize, W8, ImmOffset(arrayReg, -4), unscaled = true),
                Move(W0, RegisterOperand(W8))
            ))
            W8

        case Ord(expr, _) => generateExpression(expr, state)

        case Chr(expr, _) => 
            state.config.badChar = true
            val reg = generateExpression(expr, state)
            state.addInstructions(List(
                Move(W8, RegisterOperand(reg)),
                Test(W8, LabelOperand("#0xffffff80")),
                Csel(X1, X8, X1, Condition.ne),
                BranchConditional(Condition.ne, LabelOperand("_errBadChar")),
                StorePair(X8, XZR, SP, -STACK_ALIGNMENT, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, STACK_ALIGNMENT, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            ))
            W8

        case PairLiter(name) =>
            name match {
                case "null" => 
                    state.addInstructions(List(
                        Move(W8, ImmediateValue(0)),
                        Move(W0, RegisterOperand(W8))
                    ))
                case _ =>
            }
            W8

        case ArrayElem(ident, indices, _) => 
            state.config.outOfBounds = true
            var regW8: Register = W8
            var regW7: Register = W7
            val (valType, reg) = state.registerAllocator.getValTypeAndRegister(ident)
            val elem = valType match {
                case SynArray(innerType) => innerType
                case _ => 
                    println(s"Expected array, got $valType")
                    throw new RuntimeException("Not an array")
            }
            elem match {
                case SynString => 
                    regW8 = state.get64BitRegister(regW8)
                    regW7 = state.get64BitRegister(regW7)
                case _ => setArrayLoadType(state, elem)
            }
            val indexReg = generateExpression(indices.head, state)
            state.addInstructions(List(
                Move(W17, RegisterOperand(indexReg)),
                Move(X7, RegisterOperand(state.get64BitRegister(reg))),
                BranchLink(LabelOperand("_arrLoad4")),
                Move(regW8, RegisterOperand(regW7)),
                Move(W0, RegisterOperand(W8))
            ))
            W8
    }

    private def setArrayLoadType(state: GeneratorState, typ: SynType): Unit = typ match {
        case SynInt => state.config.intArrLoad = true
        case SynBool => state.config.charBoolArrLoad = true
        case SynChar => state.config.charBoolArrLoad = true
        case SynString => state.config.strArrLoad = true
        case SynArray(innerType) => setArrayLoadType(state, innerType)
        case _ => // Do nothing
    }
} 