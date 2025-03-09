package wacc

object Optimiser {
  def optimise(instrs: List[Instruction]): List[Instruction] = {
    // Data flow analysis
    ControlFlowGraph.buildCFG(instrs)
    
    // Graph colouring TBD

    // Peephole optimisation
    Peephole.optimise(instrs)
  }
}
