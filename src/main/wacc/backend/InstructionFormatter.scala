package wacc


object InstructionFormatter {
    def format(instructions: List[Instruction]): String = {
        instructions.map(formatInstruction).mkString("\n") ++ "\n"
    }

    def formatInstruction(instr: Instruction): String = 
        instr match {
            case DataSection() => ".data"
            case Align(n) => s".align $n"
            case TextSection() => ".text"
            case Global(name) => s".global $name"
            case Label(name) => s"$name:"
            case StorePair(reg1, reg2, base, offset, writeBack, postIncrement) 
                => formatPairOp("stp", reg1, reg2, base, offset, writeBack, postIncrement)
            case LoadPair(reg1, reg2, base, offset, writeBack, postIncrement) 
                => formatPairOp("ldp", reg1, reg2, base, offset, writeBack, postIncrement)
            case Move32(dest, src) => formatTwoOperand("mov", RegisterOperand(dest), src)
            case Move64(dest, src) => formatTwoOperand("mov", RegisterOperand(dest), src)

            case BranchLink(label) => formatOneOperand("bl", LabelOperand(label))
            case ReturnInstr() => formatNoOperand("ret")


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
        case W0 => "w0"
        case W1 => "w1"
        case W2 => "w2"
        case W3 => "w3"
        case W4 => "w4"
        case W5 => "w5"
        case W6 => "w6"
        case W7 => "w7"
        case SP => "sp"
        case FP => "fp"
        case LR => "lr"
    }  

    def formatPairOp(ins: String, r1: Register, r2: Register, 
                     base: Register, offset: Int, writeBack: Boolean, 
                     postIncrement: Boolean): String = {
        if (postIncrement) {
            s"\t$ins ${formatReg(r1)}, ${formatReg(r2)}," +
            s" [${formatReg(base)}], #$offset"  // Post-increment
        } else if (writeBack) {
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


    
}