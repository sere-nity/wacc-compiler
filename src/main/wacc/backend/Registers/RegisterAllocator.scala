package wacc

import scala.collection.mutable

/* Our allocator for allocating general purpose registers */ 
class RegisterAllocator {
    // Callee-saved registers we can use for variables
    private val allRegisters = 
        if (GlobalConfig.isGraphColoured) {
            List(T0, T1, T2, T3, T4, T5, T6, T7, T8, T9, T10)
        } else {
            List(W19, W20, W21, W22, W23, W24, W25, W26, W27, W28)
            // Not sure if these can be here as they are used for function calls primarily
            // W0, W1, W2, W3, W4, W5
        }

     // Track which registers are in use
    private val usedRegisters = mutable.Set[Register]()

    // symbol table for mapping variable names to their allocated registers
    val variableMap = mutable.Map[String, (SynType, Register)]()
    val registerMap = mutable.Map[Register, SynType]()

    def allocateRegisterForVariable(varName: String, valType: SynType): Register = {
        val reg = allocateRegister()
        variableMap += (varName -> (valType, reg))
        registerMap += (reg -> valType)
        reg
    }

    private def allocateRegister(): Register = {
        val tempReg = W18 // TEMPORARY SOLUTION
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
        // Check if this is a function parameter
        functionParamterMap.get(name) match {
            case Some(valType, reg) => (valType, reg)
            case None => 
                // If not a function paramater, check if it is a local variable??
                variableMap.get(name) match {
                    case Some(valType, reg) => (valType, reg)
                    case None => throw new RuntimeException(s"Variable $name not found")
                }
        }
    }

    def getValTypeFromRegister(reg: Register): SynType = {
        registerMap(reg)
    }

    def getUsedRegisters(): List[Register] = {
        usedRegisters.toList
    }

    // Callee-saved registers we can use for variables
    private val allFunctionRegisters = List(
        W1, W2, W3, W4, W5, W6, W7
    )

    // symbol table for mapping variable names to their allocated registers
    val functionParamterMap = mutable.Map[String, (SynType, Register)]()

    // Track which registers are in use
    private val usedParameterRegisters = mutable.Set[Register]()

    def allocateParameterRegister(): Register = {
        allFunctionRegisters.find(reg => !usedParameterRegisters.contains(reg)) match {
            case Some(reg) =>
                usedParameterRegisters += reg
                reg
            case None =>
                // TODO: implement register spilling later on if needed
                throw new RuntimeException("Out of registers")
        }
    }

    def getUsedParamaterRegisters(): List[Register] = {
        functionParamterMap.values.map(_._2).toList
    }


    def mapFunctionParametersToRegisters(params: List[Param]) = {
        // functionParamterMap.clear()
        // zip params with used parameter registers then insert into map
        params.zip(allFunctionRegisters).foreach { case (param, reg) =>
            functionParamterMap += (param.name -> (param.typex, reg))
        }
    }

    def deleteParamMappingsOnFunctionExit() = {
        functionParamterMap.clear()
        usedParameterRegisters.clear()
    }
}