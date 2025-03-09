package wacc

object ControlFlowGraph {

  case class CFGNode(id: Int, instr: Instruction, uses: List[TempRegister], defs: List[TempRegister], succ: List[Int])

  private val controlFlowGraph = List[CFGNode]()
  
  def buildCFG(instrs: List[Instruction]): Unit = { 
      
  }
}
