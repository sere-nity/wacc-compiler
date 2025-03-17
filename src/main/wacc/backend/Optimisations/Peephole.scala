package wacc

import wacc.Utils.areRegisterNumbersEqual

object Peephole {
    // transforms a list of instructions into an optimised list 
    // I *try * to do a more functional approach. Yay Scala 
    def optimise(instrs: List[Instruction]): List[Instruction] = {
        // println("Optimising code with peephole optimisations")
        // println(instrs)
        instrs
            .filterNot(isNullOp)
            .combineCompareAndBranchPairs()
            .optimiseWindowSizeTwo()
            .optimiseWindowSizeThree()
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


    // Implicit class allows for `code.combineCompareAndBranchPairs`
    implicit class slidingInstructionList(code: List[Instruction]) {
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
        def optimiseWindowSizeTwo(): List[Instruction] = {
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
                    // REMOVE REDUNDANT STORE AND LOAD
                    case (store@StoreInstr(size, src, addr, unscaled1),
                        load@LoadInstr(loadSize, dest, loadAddr, unscaled2))
                        if addr == loadAddr && src == dest && size == loadSize =>
                            // remove both store and load 
                            i += 2
                    // REDUNDANT STORE AND LOAD PAIR
                    case (StorePair(src1, src2, base1, offset1, writeBack, postIncrement1),
                        LoadPair(dest1, dest2, base2, offset2, writeBack2, postIncrement2))
                        if base1 == base2 && 
                            src1 == dest1 && 
                            src2 == dest2 && 
                            Math.abs(offset2) == Math.abs(offset1) =>
                                // remove both store and load 
                                i += 2
                 
                    // Combine consecutive stores to adjacent memory locations
                    case (StoreInstr(DoubleSize, reg1, ImmOffset(base1, offset1), unscaled1),
                        StoreInstr(DoubleSize, reg2, ImmOffset(base2, offset2), unscaled2))
                        if base1 == base2 && 
                        Math.abs(offset2 - offset1) == DoubleSize.bytes && 
                        !unscaled1 && !unscaled2 =>
                        
                        val (firstReg, secondReg, baseOffset) = 
                            if (offset1 < offset2) (reg1, reg2, offset1) else (reg2, reg1, offset2)
                        
                        result += StorePair(firstReg, secondReg, base1, baseOffset, false, false)
                        i += 2
                    
                    // Combine consecutive loads from adjacent memory locations
                    case (LoadInstr(DoubleSize, reg1, ImmOffset(base1, offset1), unscaled1),
                        LoadInstr(DoubleSize, reg2, ImmOffset(base2, offset2), unscaled2))
                        if base1 == base2 && 
                        Math.abs(offset2 - offset1) == DoubleSize.bytes && 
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
        def optimiseWindowSizeThree(): List[Instruction] = {
            val result = scala.collection.mutable.ListBuffer[Instruction]()
            var i = 0
            
            while (i < code.length - 3) {
                (code(i), code(i+1), code(i+2)) match {   
                    // REDUNDANT STORE AND LOAD WITH INSTRUCTION IN BETWEEN 
                    // Pattern: str reg, [addr] + cbz addr, _errNull + ldr reg, [addr]
                    case (StoreInstr(size, src, addr@ImmOffset(base, offset), unscaled),
                        middleInstr,
                        LoadInstr(loadSize, dest, loadAddr, loadUnscaled))
                        if  addr == loadAddr && src == dest && size == loadSize =>
                            result += middleInstr 
                            i += 3
                    // REDUNDANT STORE AND LOAD PAIR WITH INSTRUCTION IN BETWEEN
                    case (StorePair(src1, src2, base1, offset1, _, _),
                        middleInstr,
                        LoadPair(dest1, dest2, base2, offset2, _, _))
                        if base1 == base2 && 
                            src1 == dest1 && 
                            src2 == dest2 && 
                            // writeBack && postIncrement &&
                            // offset1 < 0 && offset2 > 0 &&
                            Math.abs(offset1) == Math.abs(offset2) =>
                                result += middleInstr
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