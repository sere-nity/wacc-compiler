package wacc

object Peephole {
    // transforms a list of instructions into an optimised list 
    // I *try * to do a more functional approach. Yay Scala 
    def optimise(instrs: List[Instruction]): List[Instruction] = {
        instrs.removeDeadCode()
            .slideAndFilter(isRedundant)
            .filterNot(isNullOp)
            .combineLoadStorePairs()
            .optimizeRedundantLoadStore()
    }

    // Identify if the instruction can be removed entirely
    def isNullOp(instr: Instruction): Boolean = {
        instr match {
            // Mov src->src
            case Move(_, dest, RegisterOperand(src)) if dest.equals(src) => true
            
            // Add/Sub with 0
            case AddInstr(_, dest, src1, ImmediateValue(0)) if (dest.equals(src1)) => true
            case SubInstr(_, dest, src1, ImmediateValue(0)) if (dest.equals(src1)) => true
            
            // Mul with 1
            case SMul(_, dest, src1, ImmediateValue(1)) if (dest.equals(src1)) => true
            
            // // Empty push/pop
            // case StorePair(_, _, _, _, _, _) if false => true // Placeholder for empty push
            // case LoadPair(_, _, _, _, _, _) if false => true  // Placeholder for empty pop
            
            case _ => false
        }
    }

    // Identify consecutive instructions that contradict each other
    def isRedundant(instr1: Instruction, instr2: Instruction): Boolean = {
        (instr1, instr2) match {
            // Mov back and forth
            case (Move(_, dest1, RegisterOperand(src1)), Move(_, dest2, RegisterOperand(src2))) 
                if dest1 == src2 && src1 == dest2 => true
            
            // Push then Pop with same registers (ARM64: stp/ldp)
            case (StorePair(reg1, reg2, base1, offset1, wb1, pi1), 
                LoadPair(reg3, reg4, base2, offset2, wb2, pi2))
                if reg1 == reg3 && reg2 == reg4 && 
                base1 == base2 && offset1 == offset2 => true
            
            // Double Store to same location
            case (StoreInstr(size1, src1, addr1, unscaled1),
                StoreInstr(size2, src2, addr2, unscaled2))
                if size1 == size2 && addr1 == addr2 => true
            
            // Store followed by store to same location
            case (StoreInstr(_, _, addr1, _), StoreInstr(_, _, addr2, _))
                if addr1 == addr2 => true
            
            case _ => false
        }
    }

    // Implicit class allows for `code.slideAndFilter(func)`
    implicit class slidableList(code: List[Instruction]) {
        // Slide over a list filtering consecutive elements using func(a,b)
        def slideAndFilter(func: (Instruction, Instruction) => Boolean): List[Instruction] = {
            var lastRemovedIndex = -2
            var currentIndex = 0
            val reducedCode = code.sliding(2).toList.zipWithIndex.filter(pair => pair match {
                case (List(instr1, instr2), index) => {
                    currentIndex = index
                    // If a pair was 'removed' previously, then we skip the next pair
                    if (lastRemovedIndex + 1 == index){
                        false
                    } else if (func(instr1, instr2)) {
                        lastRemovedIndex = index
                        false
                    } else {
                        true
                    }
                }
                case (_, index) => {
                    currentIndex = index
                    true
                }
            }).map(elem => elem match {
                case (list, _) => list.head
            })
            // Add the last instruction at the end if the last tuple wasn't filtered
            if (currentIndex == lastRemovedIndex) {
                reducedCode
            } else {
                reducedCode.appended(code.last)
            }
        }

        // Combine consecutive load/store instructions into paired instructions (ARM64 specific)
        def combineLoadStorePairs(): List[Instruction] = {
            var i = 0
            val result = scala.collection.mutable.ListBuffer[Instruction]()
            
            while (i < code.length - 1) {
                (code(i), code(i+1)) match {
                    // Combine consecutive stores to adjacent memory locations
                    case (StoreInstr(DoubleSize, reg1, ImmOffset(base1, offset1), unscaled1),
                        StoreInstr(DoubleSize, reg2, ImmOffset(base2, offset2), unscaled2))
                        if base1 == base2 && 
                        Math.abs(offset2 - offset1) == 8 && 
                        !unscaled1 && !unscaled2 =>
                        
                        val (firstReg, secondReg, baseOffset) = 
                            if (offset1 < offset2) (reg1, reg2, offset1) else (reg2, reg1, offset2)
                        
                        result += StorePair(firstReg, secondReg, base1, baseOffset, false, false)
                        i += 2
                    
                    // Combine consecutive loads from adjacent memory locations
                    case (LoadInstr(DoubleSize, reg1, ImmOffset(base1, offset1), unscaled1),
                        LoadInstr(DoubleSize, reg2, ImmOffset(base2, offset2), unscaled2))
                        if base1 == base2 && 
                        Math.abs(offset2 - offset1) == 8 && 
                        !unscaled1 && !unscaled2 =>
                        
                        val (firstReg, secondReg, baseOffset) = 
                            if (offset1 < offset2) (reg1, reg2, offset1) else (reg2, reg1, offset2)
                        
                        result += LoadPair(firstReg, secondReg, base1, baseOffset, false, false)
                        i += 2
                    
                    case _ =>
                        result += code(i)
                        i += 1
                }
            }
            
            // Add last instruction if needed
            if (i < code.length) {
                result += code(i)
            }
            
            result.toList
        }

        // Optimize redundant load after store with null check in between
        def optimizeRedundantLoadStore(): List[Instruction] = {
            val result = scala.collection.mutable.ListBuffer[Instruction]()
            var i = 0
            
            while (i < code.length - 3) {
                (code(i), code(i+1), code(i+2)) match {
                    // Pattern: str reg, [addr] + cmp addr, #0 + b.eq _errNull
                    case (store@StoreInstr(size, src, ImmOffset(base, offset), unscaled),
                        Compare(_, cmpReg, ImmediateValue(0)),
                        BranchConditional(Condition.eq, labelOp))
                        if base == cmpReg =>
                        
                        // Replace with store + cbz
                        result += store
                        result += CompareAndBranchZero(base, labelOp)
                        i += 3
                    
                    // Pattern: str reg, [addr] + cbz addr, _errNull + ldr reg, [addr]
                    case (store@StoreInstr(size, src, addr@ImmOffset(base, offset), unscaled),
                        CompareAndBranchZero(cbzReg, _),
                        load@LoadInstr(loadSize, dest, loadAddr, loadUnscaled))
                        if base == cbzReg && addr == loadAddr && src == dest && size == loadSize =>
                        
                        // Keep the store and null check, skip the redundant load
                        result += store
                        result += code(i+1) // Keep the null check
                        i += 3
                    
                    case _ =>
                        result += code(i)
                        i += 1
                }
            }
            
            // Add remaining instructions
            while (i < code.length) {
                result += code(i)
                i += 1
            }
            
            result.toList
        }

        def removeDeadCode(): List[Instruction] = {
            // Get the indexes of instructions to remove
            val toRemove: List[Int] = code.sliding(4).zipWithIndex.filter(quad => quad match {
                // ARM64 function epilogue pattern
                case (List(
                    LoadPair(reg1, reg2, SP, _, _, true),  // ldp fp, lr, [sp], #16
                    Move(_, X0, ImmediateValue(0)),           // mov x0, #0
                    Move(_, SP, RegisterOperand(FP)),         // mov sp, fp
                    LoadPair(reg3, reg4, SP, _, _, true)), _) =>  // ldp fp, lr, [sp], #16
                        reg1 == FP && reg2 == LR && 
                        reg3 == FP && reg4 == LR
                case _ => false
            }).map(quad => quad match {
                case (_, index) => index
            }).toList

            // Remove the EndFunc dead code from input
            code.zipWithIndex.filterNot(tuple => tuple match {
                case (instr, index) => toRemove.contains(index - 1) || 
                                    toRemove.contains(index - 2) || 
                                    toRemove.contains(index - 3)
            }).map(tuple => tuple match {
                case (instr, _) => instr
            })
        }
    }
  
}