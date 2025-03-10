package wacc

object Optimiser {
  def optimise(instrs: List[Instruction]): List[Instruction] = {
    // Data flow analysis and then graph colouring
    val newInstrs = 
      if (GlobalConfig.isGraphColoured)
        println("Graph colouring DETECTED WOOO")
        GraphColouring.applyColouring(instrs)
      else
        instrs

    // Peephole optimisation
    if (GlobalConfig.isPeepholeOptimised)
      println("Peephole optimisation DETECTED WOOO")
      Peephole.optimise(newInstrs)
    else
      newInstrs
  }
}
