package wacc

import scala.collection.mutable

/* Our allocator for allocating general purpose registers */ 
class RegisterAllocator {
    // Callee-saved registers we can use for variables
    private val allRegisters = List(
        X19, X20, X21, X22, X23, X24, X25, X26, X27, X28, X0, X1, X2, X3, X4, X5
    )

     // Track which registers are in use
    private val usedRegisters = mutable.Set[Register]()

    // symbol table for mapping variable names to their allocated registers
    val variableMap = mutable.Map[String, (SynType, Register)]()

    def allocateRegisterForVariable(varName: String, valType: SynType): Register = {
        val reg = allocateRegister()
        variableMap += (varName -> (valType, reg))
        reg
    }

    def allocateRegister(): Register = {
        val tempReg = X18 // TEMPORARY SOLUTION
        allRegisters.find(reg => !usedRegisters.contains(reg)) match {
            case Some(reg) =>
                usedRegisters += reg
                reg
            case None => tempReg
                // TODO: implement register spilling later on if needed
                // throw new RuntimeException("Out of registers")
        }
    }

    def getValTypeAndRegister(name: String): (SynType, Register) = {
        variableMap.get(name) match {
            case Some(valType, reg) => (valType, reg)
            case None => throw new RuntimeException(s"Variable $name not found")
        }
    }

    def getUsedRegisters(): List[Register] = {
        usedRegisters.toList
    }

    
}