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

    def formatInstruction(instr: Instruction)(using gc: GlobalConfig.type): String = gc.architecture match {
        case ARM64 => instr match {
            case DataSection(data) => s".data${formatData(data)}"
            case Align(n) => s".align $n"
            case Option(name) => s".option $name"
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
        // For RISC-V to work with our very ARM64-biased IR, we have to do some funky stuff.
        // Whether this is good practice or not becomes irrelevant when deadlines are involved :)
        // (I, for one, am not going to be the one who restructures the IR)
        case RISCV64 => instr match {
            // Fortunately, these instructions are all identical to their ARM64 counterparts
            case DataSection(data) => s".data${formatData(data)}"
            case Align(n) => s".align $n"
            case Option(name) => s".option $name"
            case TextSection() => ".text"
            case Global(name) => name match {
                case "main" => s".global main" // This is terrible hack that avoids needing to operate on the IR.
                case _ => s".global $name"       // We just blindly map the name 'main' to '_start' since that's the convention for RISC-V.
            }
            case Label(name) => name match {
                case "main" => s"main:" // See `case Global(name)` for details.
                case _ => s"$name:"
            }
            case WordValue(n) => s"\t.word $n"
            case AsciiValue(s) => s"\t.asciz \"$s\""
            // STORE LOAD INSTRUCTIONS
            // Formatting is handled in the respective functions.
            case StorePair(reg1, reg2, base, offset, writeBack, postIncrement) 
                => formatPairOp(InsMnem.STP, reg1, reg2, base, offset, writeBack, postIncrement)
            case LoadPair(reg1, reg2, base, offset, writeBack, postIncrement) 
                => formatPairOp(InsMnem.LDP, reg1, reg2, base, offset, writeBack, postIncrement)
            case StoreInstr(size, src, addr, unscaled) => formatStoreInstruction(size, src, addr, unscaled)
            case LoadInstr(size, src, addr, unscaled) => formatLoadInstruction(size, src, addr, unscaled)
            // MOV INSTRUCTIONS
            case Move(size, dest, src) => formatInstruction(Movz(size, dest, src)) // There is no distinction, I hope!
            case Movk(size, dest, src, lsl) =>
                s"\tli t0, -1\n" + 
                s"\tsrli t0, t0, 48\n" +
                s"\tslli t0, t0, $lsl\n" +
                s"\tnot t0, t0\n" +
                s"\tand ${formatReg(dest)}, ${formatReg(dest)}, t0\n" +
                formatInstruction(Movz(size, X9, src)) + "\n" + // this is fairly hacky. Loads the value in the src register into register T1 (or ARM register X9, as defined by our mapping)
                s"\tslli t1, t1, $lsl\n" +
                s"\tor ${formatReg(dest)}, ${formatReg(dest)}, t1\n"
            case Movz(size, dest, src) => src match
                case ImmediateValue(value) => formatTwoOperand(size, InsMnem.MOVZ, RegisterOperand(dest), src)
                case RegisterOperand(reg) => formatThreeOperand(size, InsMnem.MOV, RegisterOperand(dest), src, ImmediateValue(0)) // in this case, there is no distinction between MOV and MOVZ in RISC-V
                case _ => throw new RuntimeException("Src for MOV[Z] invalid!")
            // ADR and ADPR are often used in conjunction with labels. RISC-V cannot do that, so we need to use the %pcrel_[hi/lo] modifiers
            case SetAdrPC(dest, src) => formatInstruction(SetAdr(dest, src)) // XXX this is a hack! properly implement SetAdrPC if required instead of assuming that its behaviour can be that of ADR
            case SetAdr(dest, src) => src match {
                case LabelOperand(label) => s"\t1: ${InsMnem.toString(InsMnem.ADR)} ${formatReg(dest)}, %pcrel_hi($label)\n" +
                                            s"\taddi ${formatReg(dest)}, ${formatReg(dest)}, %pcrel_lo(1b)\n"
                case _ => formatTwoOperand(ByteSize, InsMnem.ADR, RegisterOperand(dest), src)
            }
            case AddInstr(size, dest, src1, src2) => formatThreeOperand(size, InsMnem.ADD, RegisterOperand(dest), RegisterOperand(src1), src2)
            case Compare(size, reg1, src2) => {
                gc.pcv = (reg1, src2) // In RISC-V, there is no direct equivalent for the CMP instruction
                ""
            }
            case CompareSet(size, dest, cond) => { // ... this is a real pain. To do this in RISC-V, we perform some arithmetic operation 
                { gc.pcv._2 match                  // on the two values, then use `slt` (and its variants) to set the correct value (0 or 1).
                    case ImmediateValue(value) => {                // See BranchConditional; TL;DR is that we need to load the immediate
                        gc.pcv = (gc.pcv._1, RegisterOperand(X0))  // into a register to perform the comparisons
                        s"\tli ${formatReg(X0)}, $value\n"         
                    }
                    case RegisterOperand(reg) => ""
                    case bad => throw new RuntimeException(s"Invalid second argument ($bad) for comparison!")
                } +
                { cond match
                    case wacc.Condition.eq => s"\txor t1, ${formatReg(gc.pcv._1)}, ${formatOperand(gc.pcv._2)}\n\tsltiu ${formatReg(dest)}, t1, 1\n"
                    case wacc.Condition.ne => s"\txor t1, ${formatReg(gc.pcv._1)}, ${formatOperand(gc.pcv._2)}\n\tsnez ${formatReg(dest)}, t1\n"
                    case Condition.cs => ??? 
                    case Condition.cc => ??? 
                    case Condition.mi => ???
                    case Condition.pl => ???
                    case Condition.vs => ??? 
                    case Condition.vc => ??? 
                    case Condition.hi => ???
                    case Condition.ls => ???
                    case Condition.ge => ???
                    case Condition.lt => s"\tslt ${formatReg(dest)}, ${formatReg(gc.pcv._1)}, ${formatOperand(gc.pcv._2)}\n"
                    case Condition.gt => s"\tslt ${formatReg(dest)}, ${formatOperand(gc.pcv._2)}, ${formatReg(gc.pcv._1)}\n" // XXX this might not work when they're not both registers...
                    case Condition.le => ???
                }
            }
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
            case BranchLink(LabelOperand(label)) => label match {
                case "exit" => // RISC-V doesn't link to the C standard library automatically. We must handle this case separately
                    "\tli a7, 93\n" +
                    "\tecall\n"
                case _ => s"\tcall ${formatOperand(LabelOperand(label))}"
            }
            case Branch(LabelOperand(label)) => label match {
                case s".$_ $l" => ??? // This syntax is illegal in RISC-V. Hopefully this never matches
                case _ => formatOneOperand(InsMnem.B, LabelOperand(label))
            }
            case SubInstr(size, dest, src1, src2) => formatThreeOperand(size, InsMnem.SUB, RegisterOperand(dest), RegisterOperand(src1), src2)
            // hard coded change later
            case BranchConditional(cond, LabelOperand(label)) => 
                { gc.pcv._2 match
                    case ImmediateValue(value) => {                // In the case where we compare a register to an immediate value (something
                        gc.pcv = (gc.pcv._1, RegisterOperand(X0))  // which is perfectly legal in ARM64) we need to first load that immediate
                        s"\tli ${formatReg(X0)}, $value\n"             // value into a temp register, then compare to that register.
                    }
                    case RegisterOperand(reg) => ""
                    case bad => throw new RuntimeException(s"Invalid second argument ($bad) for comparison!")
                } +
                { cond match
                    case wacc.Condition.eq => formatThreeOperandRaw("beq", RegisterOperand(gc.pcv._1), gc.pcv._2, label)
                    case wacc.Condition.ne => formatThreeOperandRaw("bne", RegisterOperand(gc.pcv._1), gc.pcv._2, label)
                    case Condition.cs => ??? // There really isn't a great equivalent for these. If needed, implement
                    case Condition.cc => ??? // these with multiple instructions.
                    case Condition.mi => formatThreeOperandRaw("blt", RegisterOperand(gc.pcv._1), RegisterOperand(X0), label) // Compare the first register with the zero register to emulate
                    case Condition.pl => formatThreeOperandRaw("bge", RegisterOperand(gc.pcv._1), RegisterOperand(X0), label) // something like `cmp x8, #0; b.mi xyz`
                    case Condition.vs => ??? // Again, no simple equivalent.
                    case Condition.vc => ??? // Implement if needed.
                    case Condition.hi => formatThreeOperandRaw("bgtu", RegisterOperand(gc.pcv._1), gc.pcv._2, label)
                    case Condition.ls => formatThreeOperandRaw("bleu", RegisterOperand(gc.pcv._1), gc.pcv._2, label)
                    case Condition.ge => formatThreeOperandRaw("bge", RegisterOperand(gc.pcv._1), gc.pcv._2, label)
                    case Condition.lt => formatThreeOperandRaw("blt", RegisterOperand(gc.pcv._1), gc.pcv._2, label)
                    case Condition.gt => formatThreeOperandRaw("bgt", RegisterOperand(gc.pcv._1), gc.pcv._2, label)
                    case Condition.le => formatThreeOperandRaw("ble", RegisterOperand(gc.pcv._1), gc.pcv._2, label)
                }
            case CompareAndBranchZero(r, lbl) => { // This is just our BranchConditional on `eq` with immediate 0.
                gc.pcv = (r, ImmediateValue(0))
                formatInstruction(BranchConditional(wacc.Condition.eq, lbl))
            }
            // case CompareAndBranchZero(r, lbl) => s"\t${InsMnem.CBZ} ${formatReg(r)}, ${lbl.label}"
            case ReturnInstr() => formatNoOperand(InsMnem.RET)
            case PrintFunction(printTypes) => formatPrintFunction(printTypes)
            case ReadFunction(readTypes) => formatReadFunction(readTypes)
            case PrintLnFunction() => format(printLnFunction)
            case Overflow() => formatOverflow()
            case DivZeroError() => formatDivZeroError()
            case BadChar() => formatBadChar()
            case Comment(comment) => s"\t# $comment"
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
        }
    }

    def formatReg(reg: Register)(using gc: GlobalConfig.type): String = gc.architecture match {
        case ARM64 => reg match {
                case X0 => "x0" case X1 => "x1" case X2 => "x2" case X3 => "x3" case X4 => "x4"
                case X5 => "x5" case X6 => "x6" case X7 => "x7" case X8 => "x8" case X9 => "x9"
                case X10 => "x10" case X11 => "x11" case X12 => "x12" case X13 => "x13" case X14 => "x14"
                case X15 => "x15" case X16 => "x16" case X17 => "x17" case X18 => "x18" case X19 => "x19"
                case X20 => "x20" case X21 => "x21" case X22 => "x22" case X23 => "x23" case X24 => "x24"
                case X25 => "x25" case X26 => "x26" case X27 => "x27" case X28 => "x28" case W0 => "w0"
                case W1 => "w1" case W2 => "w2" case W3 => "w3" case W4 => "w4" case W5 => "w5"
                case W6 => "w6" case W7 => "w7" case W8 => "w8" case W9 => "w9" case W10 => "w10"
                case W11 => "w11" case W12 => "w12" case W13 => "w13" case W14 => "w14" case W15 => "w15"
                case W16 => "w16" case W17 => "w17" case W18 => "w18" case W19 => "w19" case W20 => "w20"
                case W21 => "w21" case W22 => "w22" case W23 => "w23" case W24 => "w24" case W25 => "w25"
                case W26 => "w26" case W27 => "w27" case W28 => "w28" case W30 => "w30" case SP => "sp"
                case FP => "fp" case LR => "lr" case WFP => "wfp" case WLR => "wlr" case XZR => "xzr"
                case _ => throw new RuntimeException("Trying to print temporary register")
            }
        // Below is an attempt to create a 1-to-1 mapping between ARM64 and RISC-V registers.
        case RISCV64 => reg match {
            // Argument/Result registers
            case X0 => "a0" case X1 => "a1" case X2 => "a2" case X3 => "a3"
            case X4 => "a4" case X5 => "a5" case X6 => "a6" case X7 => "a7"
            // Frame pointer
            case FP => "s0" // s0 seems to be used as a frame pointer
            // Callee-saved variables
            case X19 => "s1" case X20 => "s2" case X21 => "s3" case X22 => "s4" case X23 => "s5"
            case X24 => "s6" case X25 => "s7" case X26 => "s8" case X27 => "s9" case X28 => "s10"
            // Local variables
            case X8 => "t0" case X9 => "t1" case X10 => "t2" case X11 => "t3"
            case X12 => "t4" case X13 => "t5" case X14 => "t6"
            case X15 => "tp" // we don't have multi-threading, so hopefully this is alright
            // Direct mappings, thank the lord
            case LR => "ra"
            case SP => "sp"
            // The stragglers
            case X16 => "s11"
            case X17 => "gp" case X18 => "gp" // this is a little iffy, i hope it ends up being ok
            // Zero register
            case XZR => "zero"
            case T0 | T1 | T2 | T3 | T4 | T5 | T6 | T7 | T8 | T9 | T10 => throw new RuntimeException("Cannot format temporary register!")
            case w => formatReg(get64BitRegister(w)) // FIXME if this hack doesn't work :)
        }
    }  
    

    def formatUnscaledOp(ins: InsMnem, reg: Register, base: Register, offset: Int)(using gc: GlobalConfig.type): String = {
        s"\t${InsMnem.toString(ins)} ${formatReg(reg)}, [${formatReg(base)}, #$offset]"
    }

    def formatPairOp(ins: InsMnem, r1: Register, r2: Register, 
                    base: Register, offset: Int, writeBack: Boolean, 
                    postIncrement: Boolean)(using gc: GlobalConfig.type): String = {
        gc.architecture match
            case ARM64 => {
                val bigR1 = get64BitRegister(r1)
                val bigR2 = get64BitRegister(r2)
                // XXX remove this eventually as this will be redundant
                // If I forget to remove this and you spot this comment, enjoy this cool cuneiform character: 𒀱
                val commentPrefix = gc.architecture match
                    case ARM64 => "//"
                    case RISCV64 => "#"
                
                if (postIncrement) {
                    s"\t$commentPrefix pop {$bigR1, $bigR2}\n" +
                    s"\t${InsMnem.toString(ins)} ${formatReg(bigR1)}, ${formatReg(bigR2)}," +
                    s" [${formatReg(base)}], #$offset"
                } else if (writeBack) {
                    s"\t$commentPrefix push {$bigR1, $bigR2}\n" + 
                    s"\t${InsMnem.toString(ins)} ${formatReg(bigR1)}, ${formatReg(bigR2)}, [${formatReg(base)}, #$offset]!"
                } else {
                    s"\t${InsMnem.toString(ins)} ${formatReg(bigR1)}, ${formatReg(bigR2)}, [${formatReg(base)}, #$offset]"
                }
            }
            case RISCV64 => {
                // RISC-V doesn't have `stp` or `ldp` instructions. We have to do it in multiple instructions
                s"\t# stp/ldp\n" +
                { if (postIncrement) {
                    s"\t${InsMnem.toString(ins)} ${formatReg(r1)}, 0(${formatReg(base)})\n" +
                    s"\t${InsMnem.toString(ins)} ${formatReg(r2)}, 8(${formatReg(base)})\n" +
                    s"\taddi ${formatReg(base)}, ${formatReg(base)}, ${offset}"
                } else if (writeBack) {
                    s"\taddi ${formatReg(base)}, ${formatReg(base)}, ${offset}"
                    s"\t${InsMnem.toString(ins)} ${formatReg(r1)}, 0(${formatReg(base)})\n" +
                    s"\t${InsMnem.toString(ins)} ${formatReg(r2)}, 8(${formatReg(base)})\n" 
                } else {
                    s"\t${InsMnem.toString(ins)} ${formatReg(r1)}, 0(${formatReg(base)})\n" +
                    s"\t${InsMnem.toString(ins)} ${formatReg(r2)}, 8(${formatReg(base)})\n"
                } }
            }
    }  

    def formatOperand(op: Operand)(using gc: GlobalConfig.type): String = {
        val immediatePrefix = gc.architecture match { case ARM64 => "#" case RISCV64 => "" } // RISC-V immediates do not have any sort of prefix
                                                                                             // How efficient!

        op match
            case ImmediateValue(value) => s"$immediatePrefix$value"
            case RegisterOperand(reg) => formatReg(reg)
            case LabelOperand(label) => gc.architecture match
                case ARM64 => s"$label"
                case RISCV64 =>
                    label match {
                        case s":lo12:$rest" => s"%lo($rest)" // 
                        case _ => s"$label"
                    }
            case _ => throw new RuntimeException("Invalid operand for formatting!")
         
    }

    def formatNoOperand(mnemonic: InsMnem)(using gc: GlobalConfig.type): String = 
        s"\t${InsMnem.toString(mnemonic)}"

    def formatOneOperand(ins: InsMnem, op: Operand)(using gc: GlobalConfig.type): String = 
    s"\t${InsMnem.toString(ins)} ${formatOperand(op)}"


    def formatTwoOperand(size: StoreSize, ins: InsMnem, op1: Operand, op2: Operand)(using gc: GlobalConfig.type): String = {
        val newOp1 = convertRegto64bit(size, op1)
        val newOp2 = convertRegto64bit(size, op2)
        (ins, newOp1, newOp2) match {
            case (InsMnem.B, newOp1: Condition, label: LabelOperand) =>
                s"\t${InsMnem.toString(ins)}.${newOp1.toString()} ${label.label}"
            case _ =>
                s"\t${InsMnem.toString(ins)} ${formatOperand(newOp1)}, ${formatOperand(newOp2)}"
        }
    }

    // Despite this function's generic name, it's pretty much only used for RISC-V conditional branching.
    // Apologies if I've mislead you
    def formatThreeOperandRaw(insString: String, op1: Operand, op2: Operand, label: String)(using gc: GlobalConfig.type): String =
        s"\t$insString ${formatOperand(op1)}, ${formatOperand(op2)}, $label"

    def formatThreeOperand(size: StoreSize, ins: InsMnem, op1: Operand, op2: Operand, op3: Operand)(using gc: GlobalConfig.type): String = {
        val newOp1 = convertRegto64bit(size, op1)
        val newOp2 = op2
        val newOp3 = op3
        s"\t${InsMnem.toString(ins)} ${formatOperand(newOp1)}, ${formatOperand(newOp2)}, ${formatOperand(newOp3)}"
    }

    def formatFourOperand(size: StoreSize, ins: InsMnem, op1: Operand, op2: Operand, op3: Operand, op4: Operand)(using gc: GlobalConfig.type): String = {
        val newOp1 = convertRegto64bit(size, op1)
        val newOp2 = convertRegto64bit(size, op2)
        val newOp3 = convertRegto64bit(size, op3)
        val newOp4 = convertRegto64bit(size, op4)
        s"\t${InsMnem.toString(ins)} ${formatOperand(newOp1)}, ${formatOperand(newOp2)}, ${formatOperand(newOp3)}, ${formatOperand(newOp4)}"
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

    def formatData(data: List[String])(using gc: GlobalConfig.type): String = {
        val commentPrefix = gc.architecture match
            case ARM64 => "//"
            case RISCV64 => "#"

        data.zipWithIndex.map { case (d, n) =>
            s"\n$commentPrefix length of .L.str$n" +
            s"\n\t.word ${d.length}" +
            s"\n.L.str$n:" +
            s"\n\t.asciz \"$d\""
        }.mkString
    }

    def formatStoreInstruction(size: StoreSize, src: Register, addr: MemoryOperand, unscaled: Boolean)(using gc: GlobalConfig.type): String = {
        val mnemonic = pickStoreMnemonic(size, unscaled)
        val regStr   = formatReg(src)
        gc.architecture match {
            case ARM64 => {
                val addrStr = formatMemoryOperand(addr)
                s"\t$mnemonic $regStr, $addrStr"
            }
            case RISCV64 =>
                addr match
                    case ImmOffset(base, offset) =>
                        s"\t$mnemonic $regStr, $offset(${formatReg(base)})"
                    case RegOffset(base, index, shift) => // Unfortunately, there is no easy way to do this in RISC-V. This method involves
                        s"\tslli t0, $index, $shift\n" +  // Shifting the value in `index` `shift` digits left
                        s"\tadd t1, $base, t0\n" +        // Storing the computed address in t1
                        s"\t$mnemonic $regStr t1"         // Storing the value in src into the address in t1
        }
    }

    def formatLoadInstruction(size: StoreSize, dest: Register, addr: MemoryOperand, unscaled: Boolean)(using gc: GlobalConfig.type): String = {
        val mnemonic = pickLoadMnemonic(size, unscaled)
        val regStr   = formatReg(dest)
        gc.architecture match {
            case ARM64 => {
                val addrStr = formatMemoryOperand(addr)
                s"\t$mnemonic $regStr, $addrStr"
            }
            case RISCV64 =>
                addr match
                    case ImmOffset(base, offset) =>
                        s"\t$mnemonic $regStr, $offset(${formatReg(base)})"
                    case RegOffset(base, index, shift) => // Similar to above; involves
                        s"\tslli t0, $index, $shift\n" +  // Shifting the value in `index` `shift` digits left
                        s"\tadd t1, $base, t0\n" +        // Storing the computed address in t1
                        s"\t$mnemonic $regStr t1"         // Loading from the value in t1
        }
    }

    private def formatMemoryOperand(addr: MemoryOperand)(using gc: GlobalConfig.type): String = addr match
        case ImmOffset(base, offset) =>
            s"[${formatReg(base)}, #$offset]"
        case RegOffset(base, index, shift) =>
            s"[${formatReg(base)}, ${formatReg(index)}, lsl #$shift]"

    private def pickStoreMnemonic(size: StoreSize, unscaled: Boolean)(using gc: GlobalConfig.type): String = gc.architecture match {
        case ARM64 => {
            (size, unscaled) match {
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
        }
        case RISCV64 => {
            (size, unscaled) match {
                case (ByteSize,   _) => "sb" // There doesn't seem to be any distinction for scaled vs. unscaled in RISC-V
                case (HalfSize,   _) => "sh"
                case (WordSize,   _) => "sw"
                case (DoubleSize, _) => "sw" // It seems like this is done for ARM64 as well?
            }
        }
    }

    private def pickLoadMnemonic(size: StoreSize, unscaled: Boolean)(using gc: GlobalConfig.type): String = gc.architecture match {
        case ARM64 => {
            (size, unscaled) match {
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
        }
        case RISCV64 => {
            (size, unscaled) match {
                case (ByteSize,   _) => "lb"
                case (HalfSize,   _) => "lh"
                case (WordSize,   _) => "lw"
                case (DoubleSize, _) => "lw" // See pickStoreMnemonic
            }
        }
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