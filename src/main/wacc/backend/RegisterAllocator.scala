package wacc

import scala.collection.mutable

/* Our allocator for allocating general purpose registers */ 
class RegisterAllocator {
    // Callee-saved registers we can use for variables
    private val availableRegisters = List(
        X19, X20, X21, X22, X23, X24, X25, X26, X27, X28
    )

     // Track which registers are in use
    private val usedRegisters = mutable.Set[Register]()

    // symbol table for mapping variable names to their allocated registers
    private val variableMap = mutable.Map[String, Register]()

    def allocateRegisterForVariable(varName: String): Register = {
        val reg = allocateRegister()
        variableMap += (varName -> reg)
        reg
    }

    def allocateRegister(): Register = {
        val tempReg = X18 // TEMPORARY SOLUTION
        availableRegisters.find(reg => !usedRegisters.contains(reg)) match {
            case Some(reg) =>
                usedRegisters += reg
                reg
            case None => tempReg
                // TODO: implement register spilling later on if needed
                // throw new RuntimeException("Out of registers")
        }
    }

    def getUsedRegisters(): List[Register] = {
        usedRegisters.toList
    }

    
}