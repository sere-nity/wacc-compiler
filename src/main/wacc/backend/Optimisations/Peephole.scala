package wacc

import wacc.Utils.areRegisterNumbersEqual

object Peephole {
    // transforms a list of instructions into an optimised list 
    // I *try * to do a more functional approach. Yay Scala 
    def optimise(instrs: List[Instruction]): List[Instruction] = {
        println("Optimising code with peephole optimisations")
        println(instrs)
        instrs
            .filterPair(isInstructionPairRedundant)
            .filterNot(isNullOp)
            .combineCompareAndBranchPairs()
            .combineRedundantInstrsSizeTwo()
            .combineRedundantInstrsSizeThree()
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
            
            case _ => false
        }
    }

    // Identify consecutive instructions that can be REMOVED ENTIRELY
    def isInstructionPairRedundant(instr1: Instruction, instr2: Instruction): Boolean = {
        (instr1, instr2) match {
            // Mov back and forth
            case (Move(_, dest1, RegisterOperand(src1)), Move(_, dest2, RegisterOperand(src2))) 
                if dest1 == src2 && src1 == dest2 => true
            
            // Push then Pop with same registers (ARM64: stp/ldp)
            case (StorePair(reg1, reg2, base1, offset1, wb1, pi1), 
                LoadPair(reg3, reg4, base2, offset2, wb2, pi2))
                if reg1 == reg3 && reg2 == reg4 && 
                base1 == base2 && offset1 == offset2 => true
            
            case _ => false
        }
    }

    // Implicit class allows for `code.slideAndFilter(func)`
    implicit class slidingInstructionList(code: List[Instruction]) {
        // Slide over a list filtering consecutive elements using func(a,b)
        def filterPair(func: (Instruction, Instruction) => Boolean): List[Instruction] = {
              // If empty or only 1 instruction, there's nothing to pair or slide over
            if (code.length < 2) {
                return code
            }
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


        def combineCompareAndBranchPairs(): List[Instruction] = {
            val result = scala.collection.mutable.ListBuffer[Instruction]()
            var i = 0
            
            while (i < code.length - 3) {
                (code(i), code(i+1), code(i+2)) match {
                    // REPLACE Cmp + B.eq with Cbz
                    case (store@StoreInstr(size, src, ImmOffset(base, offset), _),
                        Compare(_, cmpReg, ImmediateValue(0)),
                        BranchConditional(Condition.eq, labelOp))
                        // just checking for equality without 
                        // consideration of prefix
                        if areRegisterNumbersEqual(base, cmpReg) =>
                            result += store
                            result += CompareAndBranchZero(base, labelOp)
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

        // Remvoe redundant load after store with NO INSTRUCTIONS IN BETWEEN
        def combineRedundantInstrsSizeTwo(): List[Instruction] = {
            var i = 0
            val result = scala.collection.mutable.ListBuffer[Instruction]()
            
            while (i < code.length - 1) {
                (code(i), code(i+1)) match {
                    // DUPLICATE MOVES
                    case (Move(size, dest1, src1), Move(_, dest2, src2))
                        if dest1 == dest2 && src1 == src2 =>
                            // Keep only the first move instruction
                            result += code(i)
                            i += 2
                    case (store@StoreInstr(size, src, addr, unscaled1),
                        load@LoadInstr(loadSize, dest, loadAddr, unscaled2))
                        if addr == loadAddr && src == dest && size == loadSize =>
                            // Keep only the store instruction
                            result += store
                            i += 2
                 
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

      
        // Optimize redundant load after store with ONE INSTRUCTION IN BETWEEN 
        def combineRedundantInstrsSizeThree(): List[Instruction] = {
            val result = scala.collection.mutable.ListBuffer[Instruction]()
            var i = 0
            
            while (i < code.length - 3) {
                (code(i), code(i+1), code(i+2)) match {   
                    // Pattern: str reg, [addr] + cbz addr, _errNull + ldr reg, [addr]
                    case (store@StoreInstr(size, src, addr@ImmOffset(base, offset), unscaled),
                        middleInstr,
                        load@LoadInstr(loadSize, dest, loadAddr, loadUnscaled))
                        if  addr == loadAddr && src == dest && size == loadSize =>
                            result += store
                            result += middleInstr // Keep the instruction in between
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
        
    }
  
}