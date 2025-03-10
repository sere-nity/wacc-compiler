package wacc

object Utils {
  def isXRegister(reg: Register): Boolean = reg match {
    case X0 | X1 | X2 | X3 | X4 | X5 | X6 | X7 | X8 | X9 | X10 | X11 | X12 | X13 | X14 | X15 |
        X16 | X17 | X18 | X19 | X20 | X21 | X22 | X23 | X24 | X25 | X26 | X27 | X28 | 
        SP | FP | LR | XZR => true
    case _ => false
  }

  def isWRegister(reg: Register): Boolean = reg match {
    case W0 | W1 | W2 | W3 | W4 | W5 | W6 | W7 | W8 | W9 | W10 | W11 | W12 | W13 | W14 | W15 |
        W16 | W17 | W18 | W19 | W20 | W21 | W22 | W23 | W24 | W25 | W26 | W27 | W28 | W30 |
        WFP | WLR => true
    case _ => false
  }

  def areRegisterNumbersEqual(reg1: Register, reg2: Register): Boolean = {
    // Special case for special registers
    if (reg1 == reg2) return true
    
    // Use the existing mapping to check if registers are 32/64-bit variants of each other
    if (get64BitRegister(reg1) == reg2 || get64BitRegister(reg2) == reg1) return true
    
    // Check if both are 32-bit variants of the same 64-bit register
    if (is32Bit(reg1) && is32Bit(reg2)) {
      return get64BitRegister(reg1) == get64BitRegister(reg2)
    }
    
    return false
  }
}