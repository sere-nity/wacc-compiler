package wacc

object Utils {
   // Helper functions to identify register types
  def isXRegister(reg: Register): Boolean = 
    reg.toString.startsWith("X") || reg == SP || reg == FP || reg == LR
    
  def isWRegister(reg: Register): Boolean = 
    reg.toString.startsWith("W")
}