package wacc


object InstructionFormatter {
    def format(instructions: List[Instruction]): String = {
        instructions.map(formatInstruction).mkString("\n") ++ "\n"
    }

    def formatInstruction(instr: Instruction): String = 
        instr match {
            case DataSection(data) => s".data${formatData(data)}"
            case Align(n) => s".align $n"
            case TextSection() => ".text"
            case Global(name) => s".global $name"
            case Label(name) => s"$name:"
            case StorePair(reg1, reg2, base, offset, writeBack, postIncrement) 
                => formatPairOp("stp", reg1, reg2, base, offset, writeBack, postIncrement)
            case LoadPair(reg1, reg2, base, offset, writeBack, postIncrement) 
                => formatPairOp("ldp", reg1, reg2, base, offset, writeBack, postIncrement)
            case Store(reg, base, offset) => formatUnscaledOp("str", reg, base, offset)
            case StoreUnscaled(reg, base, offset) =>
                formatUnscaledOp("stur", reg, base, offset)
            case LoadUnscaled(reg, base, offset) =>
                formatUnscaledOp("ldur", reg, base, offset)
            case Move32(dest, src) => formatTwoOperand("mov", RegisterOperand(dest), src)
            case Move64(dest, src) => formatTwoOperand("mov", RegisterOperand(dest), src)
            case SetAdrPC(dest, src) => formatTwoOperand("adrp", RegisterOperand(dest), src)
            case AddInstr(dest, src1, src2) => formatThreeOperand("add", RegisterOperand(dest), RegisterOperand(src1), src2)
            case Compare(reg1, src2) => formatTwoOperand("cmp", RegisterOperand(reg1), src2)
            case CompareSet(dest, cond) => formatTwoOperand("cset", RegisterOperand(dest), LabelOperand(cond.toString()))
            case CompareForMul(dest64, dest32, label) => formatThreeOperand("cmp", RegisterOperand(dest64), RegisterOperand(dest32), label)
            case AddS(dest, src1, src2) => formatThreeOperand("adds", RegisterOperand(dest), RegisterOperand(src1), src2)
            case SubS(dest, src1, src2) => formatThreeOperand("subs", RegisterOperand(dest), RegisterOperand(src1), src2)
            case NegS(dest, src) => formatTwoOperand("negs", RegisterOperand(dest), src)
            case SMul(dest, src1, src2) => formatThreeOperand("smull", RegisterOperand(dest), RegisterOperand(src1), src2)
            case StDiv(dest, src1, src2) => formatThreeOperand("sdiv", RegisterOperand(dest), src1, src2)
            case MSub(dest, divReg, src1, src2) => formatFourOperand("msub", RegisterOperand(dest), RegisterOperand(divReg), src1, src2)
            case Test(dest, against) => formatTwoOperand("tst", RegisterOperand(dest), against)
            case Csel(dest, src1, src2, cond) => formatFourOperand("csel", RegisterOperand(dest), RegisterOperand(src1), RegisterOperand(src2), LabelOperand(cond.toString()))
            case BranchLink(label) => formatOneOperand("bl", LabelOperand(label))
            case Branch(label) => formatOneOperand("b", LabelOperand(label))
            // hard coded change later
            case BranchConditional(cond, label) => s"\tb.${cond.toString()} $label"
            case ReturnInstr() => formatNoOperand("ret")
            case PrintFunction(printTypes) => formatPrintFunction(printTypes)
            case ReadFunction(readTypes) => formatReadFunction(readTypes)
            case PrintLnFunction() => formatPrintLnFunction()
            case Overflow() => formatOverflow()
            case DivZeroError() => formatDivZeroError()
            case BadChar() => formatBadChar()
            case Comment(comment) => s"\t// $comment"
            case Malloc() => formatMalloc()
            case ArrayOutOfBounds() => formatArrayOutOfBounds()
            case IntArrStore() => intArrayStore
            case CharBoolArrStore() => charBoolArrayStore
            case StrArrStore() => strArrayStore
            case IntArrLoad() => intArrayLoad
            case CharBoolArrLoad() => charBoolArrayLoad
            case StrArrLoad() => strArrayLoad
        }
    
 
        

    def formatReg(reg: Register): String = reg match {
        case X0 => "x0"
        case X1 => "x1"
        case X2 => "x2"
        case X3 => "x3"
        case X4 => "x4"
        case X5 => "x5"
        case X6 => "x6"
        case X7 => "x7"
        case X8 => "x8"
        case X9 => "x9"
        case X10 => "x10"
        case X11 => "x11"
        case X12 => "x12"
        case X13 => "x13"
        case X14 => "x14"
        case X15 => "x15"
        case X16 => "x16"
        case X17 => "x17"
        case X18 => "x18"
        case X19 => "x19"
        case X20 => "x20"
        case X21 => "x21"
        case X22 => "x22"
        case X23 => "x23"
        case X24 => "x24"
        case X25 => "x25"
        case X26 => "x26"
        case X27 => "x27"
        case X28 => "x28"
        case W0 => "w0"
        case W1 => "w1"
        case W2 => "w2"
        case W3 => "w3"
        case W4 => "w4"
        case W5 => "w5"
        case W6 => "w6"
        case W7 => "w7"
        case W8 => "w8"
        case W9 => "w9"
        case W10 => "w10"
        case W11 => "w11"
        case W12 => "w12"
        case W13 => "w13"
        case W14 => "w14"
        case W15 => "w15"
        case W16 => "w16"
        case W17 => "w17"
        case W18 => "w18"
        case W19 => "w19"
        case W20 => "w20"
        case W21 => "w21"
        case W22 => "w22"
        case W23 => "w23"
        case W24 => "w24"
        case W25 => "w25"
        case W26 => "w26"
        case W27 => "w27"
        case W28 => "w28"
        case SP => "sp"
        case FP => "fp"
        case LR => "lr"
        case WFP => "wfp"
        case WLR => "wlr"
        case XZR => "xzr"
    }  

    def formatUnscaledOp(ins: String, reg: Register, base: Register, offset: Int): String = {
        s"\t$ins ${formatReg(reg)}, [${formatReg(base)}, #$offset]"
    }

    def formatPairOp(ins: String, r1: Register, r2: Register, 
                     base: Register, offset: Int, writeBack: Boolean, 
                     postIncrement: Boolean): String = {
        if (postIncrement) {
            // Need to fix => fp, lr -> r1, r2 (if not xzr)
            s"\t// pop {$r1, $r2}\n" +
            s"\t$ins ${formatReg(r1)}, ${formatReg(r2)}," +
            s" [${formatReg(base)}], #$offset"  // Post-increment
        } else if (writeBack) {
            s"\t// push {$r1, $r2}\n" + 
            s"\t$ins ${formatReg(r1)}, ${formatReg(r2)}, [${formatReg(base)}, #$offset]!" // Pre-increment
        } else {
            s"\t$ins ${formatReg(r1)}, ${formatReg(r2)}, [${formatReg(base)}, #$offset]"  // No increment
        }
    }  

    def formatOperand(op: Operand): String = op match {
        case ImmediateValue(value) => s"#$value"
        case RegisterOperand(reg) => formatReg(reg)
        case LabelOperand(label) => s"$label"
    }

    def formatNoOperand(mnemonic: String): String = 
        s"\t$mnemonic"
    def formatOneOperand(ins: String, op: Operand): String = 
        s"\t$ins ${formatOperand(op)}"

    def formatTwoOperand(ins: String, op1: Operand, op2: Operand): String = {
        s"\t$ins ${formatOperand(op1)}, ${formatOperand(op2)}"
    }
    def formatThreeOperand(ins: String, op1: Operand, op2: Operand, op3: Operand): String = {
        s"\t$ins ${formatOperand(op1)}, ${formatOperand(op2)}, ${formatOperand(op3)}"
    }
    def formatFourOperand(ins: String, op1: Operand, op2: Operand, op3: Operand, op4: Operand): String = {
        s"\t$ins ${formatOperand(op1)}, ${formatOperand(op2)}, ${formatOperand(op3)}, ${formatOperand(op4)}"
    }
    def formatData(data: List[String]): String = {
        data.zipWithIndex.map { case (d, n) =>
            s"\n// length of .L.str$n" +
            s"\n\t.word ${d.length}" +
            s"\n.L.str$n:" +
            s"\n\t.asciz \"$d\""
        }.mkString
    }
    def formatPrintFunction(valTypes: List[SemType]): String = 
        valTypes.map {
            case IntType => intPrint
            case CharType => charPrint
            case BoolType => boolPrint
            case StringType => stringPrint
            case PairType(fst, snd) => pairPrint
            case ArrayType(elem) => "to be implemented"
            case UnknownType => "to be implemented"
        }.mkString("\n")
    
    def formatReadFunction(valTypes: List[SynType]): String = 
        valTypes.map {
            case SynInt => intRead
            case SynChar => charRead
            case _ => "read can only be used for int and char"
        }.mkString("\n")
    
    def formatOverflow(): String = overflowFunc
    def formatDivZeroError(): String = divZeroErrorFunc
    def formatBadChar(): String = badCharFunc
    def formatMalloc(): String = mallocFunc
    def formatArrayOutOfBounds(): String = arrayOutOfBoundsFunc
}