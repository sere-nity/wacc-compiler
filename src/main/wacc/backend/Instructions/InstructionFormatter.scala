package wacc


object InstructionFormatter {
    def format(instructions: List[Instruction])(using gc: GlobalConfig.type): String = {
        val sb = new StringBuilder()
        instructions.foreach { instr =>
        sb.append(formatInstruction(instr))
        sb.append('\n')
        }
        sb.toString()
    }

    def formatInstruction(instr: Instruction)(using gc: GlobalConfig.type): String = 
        instr match {
            case DataSection(data) => s".data${formatData(data)}"
            case Align(n) => s".align $n"
            case TextSection() => ".text"
            case Global(name) => s".global $name"
            case Label(name) => s"$name:"
            case WordValue(n) => s"\t.word $n"
            case AsciiValue(s) => s"\t.asciz \"$s\""
            // STORE LOAD INSTRUCTIONS
            case StorePair(reg1, reg2, base, offset, writeBack, postIncrement) 
                => formatPairOp(InsMnem.STP, reg1, reg2, base, offset, writeBack, postIncrement)
            case LoadPair(reg1, reg2, base, offset, writeBack, postIncrement) 
                => formatPairOp(InsMnem.LDP, reg1, reg2, base, offset, writeBack, postIncrement)
            case StoreInstr(size, src, addr, unscaled) => formatStoreInstruction(size, src, addr, unscaled)
            case LoadInstr(size, src, addr, unscaled) => formatLoadInstruction(size, src, addr, unscaled)
            // MOV INSTRUCTIONS
            case Move(size, dest, src) => formatTwoOperand(size, InsMnem.MOV, RegisterOperand(dest), src)
            case Movk(size, dest, src, lsl) => formatThreeOperand(size, InsMnem.MOVK, RegisterOperand(dest), src, LabelOperand(s"lsl $lsl"))
            case Movz(size, dest, src) => formatTwoOperand(size, InsMnem.MOVZ, RegisterOperand(dest), src)
            case SetAdrPC(dest, src) => formatTwoOperand(ByteSize ,InsMnem.ADRP, RegisterOperand(dest), src)
            case SetAdr(dest, src) => formatTwoOperand(ByteSize, InsMnem.ADR, RegisterOperand(dest), src)
            case AddInstr(size, dest, src1, src2) => formatThreeOperand(size, InsMnem.ADD, RegisterOperand(dest), RegisterOperand(src1), src2)
            case Compare(size, reg1, src2) => formatTwoOperand(size, InsMnem.CMP, RegisterOperand(reg1), src2)
            case CompareSet(size, dest, cond) => formatTwoOperand(size, InsMnem.CSET, RegisterOperand(dest), LabelOperand(cond.toString()))
            case CompareForMul(size, dest64, dest32, label) => formatThreeOperand(size, InsMnem.CMP, RegisterOperand(dest64), RegisterOperand(dest32), label)
            // ARITHMETIC INSTRUCTIONS
            case AddS(size, dest, src1, src2) => formatThreeOperand(size, InsMnem.ADDS, RegisterOperand(dest), RegisterOperand(src1), src2)
            case SubS(size, dest, src1, src2) => formatThreeOperand(size, InsMnem.SUBS, RegisterOperand(dest), RegisterOperand(src1), src2)
            case NegS(size, dest, src) => formatTwoOperand(size, InsMnem.NEGS, RegisterOperand(dest), src)
            case SMul(size, dest, src1, src2) => formatThreeOperand(size, InsMnem.SMULL, RegisterOperand(dest), RegisterOperand(src1), src2)
            case StDiv(size, dest, src1, src2) => formatThreeOperand(size, InsMnem.SDIV, RegisterOperand(dest), src1, src2)
            case MSub(size, dest, divReg, src1, src2) => formatFourOperand(size, InsMnem.MSUB, RegisterOperand(dest), RegisterOperand(divReg), src1, src2)
            case Test(size, dest, against) => formatTwoOperand(size, InsMnem.TST, RegisterOperand(dest), against)
            case Csel(size, dest, src1, src2, cond) => formatFourOperand(size, InsMnem.CSEL, RegisterOperand(dest), RegisterOperand(src1), RegisterOperand(src2), LabelOperand(cond.toString()))
            case BranchLink(label) => formatOneOperand(InsMnem.BL, label)
            case Branch(label) => formatOneOperand(InsMnem.B, label)
            case SubInstr(size, dest, src1, src2) => formatThreeOperand(size, InsMnem.SUB, RegisterOperand(dest), RegisterOperand(src1), src2)
            // hard coded change later
            case BranchConditional(cond, label) => formatTwoOperand(ByteSize, InsMnem.B, cond, label)
            case CompareAndBranchZero(r, lbl) => formatTwoOperand(ByteSize, InsMnem.CBZ, RegisterOperand(r), LabelOperand(lbl.label))
            // case CompareAndBranchZero(r, lbl) => s"\t${InsMnem.CBZ} ${formatReg(r)}, ${lbl.label}"
            case ReturnInstr() => formatNoOperand(InsMnem.RET)
            case PrintFunction(printTypes) => formatPrintFunction(printTypes)
            case ReadFunction(readTypes) => formatReadFunction(readTypes)
            case PrintLnFunction() => format(printLnFunction)
            case Overflow() => formatOverflow()
            case DivZeroError() => formatDivZeroError()
            case BadChar() => formatBadChar()
            case Comment(comment) => s"\t// $comment"
            case Malloc() => formatMalloc()
            case ArrayOutOfBounds() => formatArrayOutOfBounds()
            case IntArrStore() => format(intArrayStore)
            case CharBoolArrStore() => format(charBoolArrayStore)
            case StrArrStore() => format(strArrayStore)
            case IntArrLoad() => format(intArrayLoad)
            case CharBoolArrLoad() => format(charBoolArrayLoad)
            case StrArrLoad() => format(strArrayLoad)
            case NullErr() => format(strErrorNull)
            case PairFree() => format(freePair)
            //case WordValue(n) => s"\t.word $n"
            //case AsciiValue(s) => s"\t.asciz \"$s\""
       }
 

    def formatReg(reg: Register)(using gc: GlobalConfig.type): String = reg match {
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
        case W30 => "w30"
        case SP => "sp"
        case FP => "fp"
        case LR => "lr"
        case WFP => "wfp"
        case WLR => "wlr"
        case XZR => "xzr"
        case _ => throw new RuntimeException("Trying to print temporary register")
    }  

    def formatUnscaledOp(ins: InsMnem, reg: Register, base: Register, offset: Int)(using gc: GlobalConfig.type): String = {
        s"\t${InsMnem.toArm64String(ins)} ${formatReg(reg)}, [${formatReg(base)}, #$offset]"
    }

    def formatPairOp(ins: InsMnem, r1: Register, r2: Register, 
                    base: Register, offset: Int, writeBack: Boolean, 
                    postIncrement: Boolean)(using gc: GlobalConfig.type): String = {
        val bigR1 = get64BitRegister(r1)
        val bigR2 = get64BitRegister(r2)
        if (postIncrement) {
            s"\t// pop {$bigR1, $bigR2}\n" +
            s"\t${InsMnem.toArm64String(ins)} ${formatReg(bigR1)}, ${formatReg(bigR2)}," +
            s" [${formatReg(base)}], #$offset"
        } else if (writeBack) {
            s"\t// push {$bigR1, $bigR2}\n" + 
            s"\t${InsMnem.toArm64String(ins)} ${formatReg(bigR1)}, ${formatReg(bigR2)}, [${formatReg(base)}, #$offset]!"
        } else {
            s"\t${InsMnem.toArm64String(ins)} ${formatReg(bigR1)}, ${formatReg(bigR2)}, [${formatReg(base)}, #$offset]"
        }
    }  

    def formatOperand(op: Operand)(using gc: GlobalConfig.type): String = op match {
        case ImmediateValue(value) => s"#$value"
        case RegisterOperand(reg) => formatReg(reg)
        case LabelOperand(label) => s"$label"
        case _ => ""
    }

    def formatNoOperand(mnemonic: InsMnem): String = 
        s"\t${InsMnem.toArm64String(mnemonic)}"

    def formatOneOperand(ins: InsMnem, op: Operand)(using gc: GlobalConfig.type): String = 
    s"\t${InsMnem.toArm64String(ins)} ${formatOperand(op)}"


    def formatTwoOperand(size: StoreSize, ins: InsMnem, op1: Operand, op2: Operand)(using gc: GlobalConfig.type): String = {
        val newOp1 = convertRegto64bit(size, op1)
        val newOp2 = convertRegto64bit(size, op2)
        (ins, newOp1, newOp2) match {
            case (InsMnem.B, newOp1: Condition, label: LabelOperand) =>
                s"\t${InsMnem.toArm64String(ins)}.${newOp1.toString()} ${label.label}"
            case _ =>
                s"\t${InsMnem.toArm64String(ins)} ${formatOperand(newOp1)}, ${formatOperand(newOp2)}"
        }
    }

    def formatThreeOperand(size: StoreSize, ins: InsMnem, op1: Operand, op2: Operand, op3: Operand)(using gc: GlobalConfig.type): String = {
        val newOp1 = convertRegto64bit(size, op1)
        val newOp2 = op2
        val newOp3 = op3
        s"\t${InsMnem.toArm64String(ins)} ${formatOperand(newOp1)}, ${formatOperand(newOp2)}, ${formatOperand(newOp3)}"
    }

    def formatFourOperand(size: StoreSize, ins: InsMnem, op1: Operand, op2: Operand, op3: Operand, op4: Operand)(using gc: GlobalConfig.type): String = {
        val newOp1 = convertRegto64bit(size, op1)
        val newOp2 = convertRegto64bit(size, op2)
        val newOp3 = convertRegto64bit(size, op3)
        val newOp4 = convertRegto64bit(size, op4)
        s"\t${InsMnem.toArm64String(ins)} ${formatOperand(newOp1)}, ${formatOperand(newOp2)}, ${formatOperand(newOp3)}, ${formatOperand(newOp4)}"
    }

    def convertRegto64bit(size: StoreSize, op: Operand): Operand = {
        if (size == DoubleSize)
        then
            op match {
                case RegisterOperand(reg) => 
                        RegisterOperand(get64BitRegister(reg))
                case _ => op
            }
        else 
            op
    }

    def formatData(data: List[String]): String = {
        data.zipWithIndex.map { case (d, n) =>
            s"\n// length of .L.str$n" +
            s"\n\t.word ${d.length}" +
            s"\n.L.str$n:" +
            s"\n\t.asciz \"$d\""
        }.mkString
    }

    def formatStoreInstruction(size: StoreSize, src: Register, addr: MemoryOperand, unscaled: Boolean)(using gc: GlobalConfig.type): String = {
        val mnemonic = pickStoreMnemonic(size, unscaled)
        val regStr   = formatReg(src)
        val addrStr  = formatMemoryOperand(addr)
        s"\t$mnemonic $regStr, $addrStr"
    }

    def formatLoadInstruction(size: StoreSize, dest: Register, addr: MemoryOperand, unscaled: Boolean)(using gc: GlobalConfig.type): String = {
        val mnemonic = pickLoadMnemonic(size, unscaled)
        val regStr   = formatReg(dest)
        val addrStr  = formatMemoryOperand(addr)
        s"\t$mnemonic $regStr, $addrStr"
    }

    private def formatMemoryOperand(addr: MemoryOperand)(using gc: GlobalConfig.type): String = addr match {
        case ImmOffset(base, offset) =>
            s"[${formatReg(base)}, #$offset]"
        case RegOffset(base, index, shift) =>
            s"[${formatReg(base)}, ${formatReg(index)}, lsl #$shift]"
    }

    private def pickStoreMnemonic(size: StoreSize, unscaled: Boolean): String = (size, unscaled) match {
        // unscaled => stur*, normal => str*
        case (ByteSize,   true) => "sturb"
        case (HalfSize,   true) => "sturh"
        case (WordSize,   true) => "stur"
        case (DoubleSize, true) => "stur"
        case (ByteSize,   false) => "strb"
        case (HalfSize,   false) => "strh"
        case (WordSize,   false) => "str"
        case (DoubleSize, false) => "str"
    }

    private def pickLoadMnemonic(size: StoreSize, unscaled: Boolean): String = (size, unscaled) match {
        // unscaled => ldur*, normal => ldr*
        case (ByteSize,   true) => "ldurb"
        case (HalfSize,   true) => "ldurh"
        case (WordSize,   true) => "ldur"
        case (DoubleSize, true) => "ldur"
        case (ByteSize,   false) => "ldrb"
        case (HalfSize,   false) => "ldrh"
        case (WordSize,   false) => "ldr"
        case (DoubleSize, false) => "ldr"
    }


    def formatPrintFunction(valTypes: List[SemType])(using gc: GlobalConfig.type): String = 
        valTypes.map {
            case IntType => format(intPrint)
            case CharType => format(charPrint)
            case BoolType => format(boolPrint)
            case StringType => format(stringPrint)
            case PairType(fst, snd) => format(pairPrint)
            case ArrayType(elem) => "to be implemented"
            case UnknownType => "to be implemented"
        }.mkString("\n")
    
    def formatReadFunction(valTypes: List[SynType])(using gc: GlobalConfig.type): String = 
        valTypes.map {
            case SynInt => format(intRead)
            case SynChar => format(charRead)
            case SynPair(_, _) => format(intRead)
            case _ => "read can only be used for int and char"
        }.mkString("\n")
    
    def formatOverflow()(using gc: GlobalConfig.type): String = format(overflowFunc)
    def formatDivZeroError()(using gc: GlobalConfig.type): String = format(divZeroErrorFunc)
    def formatBadChar()(using gc: GlobalConfig.type): String = format(badCharFunc)
    def formatMalloc()(using gc: GlobalConfig.type): String = format(mallocFunc)
    def formatArrayOutOfBounds()(using gc: GlobalConfig.type): String = format(arrayOutOfBoundsFunc)
}