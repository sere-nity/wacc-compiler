package wacc

object Optimiser {
  def optimise(instrs: List[Instruction]): List[Instruction] = {
    // Data flow analysis
    // println(instrs.mkString("\n"))
    val newInstrs = ControlFlowGraph.applyColouring(instrs)
    // println(newInstrs.mkString("\n"))

    // Peephole optimisation
    Peephole.optimise(newInstrs)
  }
}
