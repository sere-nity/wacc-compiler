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
            case StoreUnscaled(reg, base, offset) =>
                formatUnscaledOp("stur", reg, base, offset)
            case LoadUnscaled(reg, base, offset) =>
                formatUnscaledOp("ldur", reg, base, offset)
            case Move32(dest, src) => formatTwoOperand("mov", RegisterOperand(dest), src)
            case Move64(dest, src) => formatTwoOperand("mov", RegisterOperand(dest), src)
            case SetAdrPC(dest, src) => formatTwoOperand("adrp", RegisterOperand(dest), src)
            case Add12(dest, src1, src2) => formatThreeOperand("add", RegisterOperand(dest), RegisterOperand(src1), src2)
            case BranchLink(label) => formatOneOperand("bl", LabelOperand(label))
            case ReturnInstr() => formatNoOperand("ret")
            case PrintFunction(printTypes) => formatPrintFunction(printTypes)
            case ReadFunction(readTypes) => formatReadFunction(readTypes)
            case PrintLnFunction() => formatPrintLnFunction()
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
            case PairType(fst, snd) => "to be implemented"
            case ArrayType(elem) => "to be implemented"
            case UnknownType => "to be implemented"
        }.mkString("\n")
    
    def formatReadFunction(valTypes: List[SynType]): String = 
        valTypes.map {
            case SynInt => intRead
            case SynChar => charRead
            case _ => "read can only be used for int and char"
        }.mkString("\n")
    // Ugly code corner I'm sorry :(, fix later, extremely low priority

    val intPrint = """
// length of .L._printi_str0
	.word 2
.L._printi_str0:
	.asciz "%d"
.align 4
_printi:
	// push {lr}
	stp lr, xzr, [sp, #-16]!
	mov x1, x0
	adr x0, .L._printi_str0
	bl printf
	mov x0, #0
	bl fflush
	// pop {lr}
	ldp lr, xzr, [sp], #16
	ret
"""
    val charPrint = """
// length of .L._printc_str0
	.word 2
.L._printc_str0:
	.asciz "%c"
.align 4
_printc:
	// push {lr}
	stp lr, xzr, [sp, #-16]!
	mov x1, x0
	adr x0, .L._printc_str0
	bl printf
	mov x0, #0
	bl fflush
	// pop {lr}
	ldp lr, xzr, [sp], #16
	ret
"""
    val boolPrint = """
// length of .L._printb_str0
	.word 5
.L._printb_str0:
	.asciz "false"
// length of .L._printb_str1
	.word 4
.L._printb_str1:
	.asciz "true"
// length of .L._printb_str2
	.word 4
.L._printb_str2:
	.asciz "%.*s"
.align 4
_printb:
	// push {lr}
	stp lr, xzr, [sp, #-16]!
	cmp w0, #0
	b.ne .L_printb0
	adr x2, .L._printb_str0
	b .L_printb1
.L_printb0:
	adr x2, .L._printb_str1
.L_printb1:
	ldur w1, [x2, #-4]
	adr x0, .L._printb_str2
	bl printf
	mov x0, #0
	bl fflush
	// pop {lr}
	ldp lr, xzr, [sp], #16
	ret
"""
    val stringPrint = """
// length of .L._prints_str0
	.word 4
.L._prints_str0:
	.asciz "%.*s"
.align 4
_prints:
	// push {lr}
	stp lr, xzr, [sp, #-16]!
	mov x2, x0
	ldur w1, [x0, #-4]
	adr x0, .L._prints_str0
	bl printf
	mov x0, #0
	bl fflush
	// pop {lr}
	ldp lr, xzr, [sp], #16
	ret
"""
    val intRead = """
// length of .L._readi_str0
	.word 2
.L._readi_str0:
	.asciz "%d"
.align 4
_readi:
	// X0 contains the "original" value of the destination of the read
	// allocate space on the stack to store the read: preserve alignment!
	// the passed default argument should be stored in case of EOF
	// aarch64 mandates 16-byte SP alignment at all times, might as well merge the stores
	// push {x0, lr}
	stp x0, lr, [sp, #-16]!
	mov x1, sp
	adr x0, .L._readi_str0
	bl scanf
	// pop {x0, lr}
	ldp x0, lr, [sp], #16
	ret
"""
    val charRead = """
// length of .L._readc_str0
	.word 3
.L._readc_str0:
	.asciz " %c"
.align 4
_readc:
	// X0 contains the "original" value of the destination of the read
	// allocate space on the stack to store the read: preserve alignment!
	// the passed default argument should be stored in case of EOF
	// aarch64 mandates 16-byte SP alignment at all times, might as well merge the stores
	// push {x0, lr}
	stp x0, lr, [sp, #-16]!
	mov x1, sp
	adr x0, .L._readc_str0
	bl scanf
	// pop {x0, lr}
	ldp x0, lr, [sp], #16
	ret
"""
    def formatPrintLnFunction(): String = """
// length of .L._println_str0
	.word 0
.L._println_str0:
	.asciz ""
.align 4
_println:
	// push {lr}
	stp lr, xzr, [sp, #-16]!
	adr x0, .L._println_str0
	bl puts
	mov x0, #0
	bl fflush
	// pop {lr}
	ldp lr, xzr, [sp], #16
	ret
    """
}