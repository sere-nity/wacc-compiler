package wacc

object Optimiser {
  def analyse(ast: Program) = {
    LiveVarAnalysis(ast: Program)
  }
  def optimise(instrs: List[Instruction]): List[Instruction] = {
    Peephole.optimise(instrs)
  }
}
