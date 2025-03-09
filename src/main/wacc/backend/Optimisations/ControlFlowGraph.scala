package wacc

import scala.collection.mutable

object ControlFlowGraph {

  case class CFGNode(id: Int, instr: Instruction, uses: mutable.Set[TempRegister], defs: mutable.Set[TempRegister], succ: mutable.ListBuffer[Int])

  private val controlFlowGraph = mutable.ListBuffer[CFGNode]()
  private val labelIdMap = mutable.Map[String, Int]()  

  def buildCFG(instrs: List[Instruction]): Unit = { 
    // Nvm will do a two pass approach assigning everything an id first
    // and storing ids of labels then second pass will build the CFG
    println("Building CFG\n------------------")
    initialiseCFG(instrs)
    finishBuildingCFG()
    println(controlFlowGraph.mkString("\n"))
    println("------------------\nFinished building CFG")
  }

  def initialiseCFG(instrs: List[Instruction]): Unit = {
    for (i <- instrs.indices) {
        val instr = instrs(i)
        val uses = mutable.Set[TempRegister]()
        val defs = mutable.Set[TempRegister]()
        val succ = mutable.ListBuffer[Int](i + 1)
        // MOST IMPORTANT PART for first pass
        instrs(i) match
          case Label(name) => 
            labelIdMap += (name -> i)
          case _ => // Do nothing
        controlFlowGraph += CFGNode(i, instr, uses, defs, succ)
    }
  }
  
  // Second pass - Adds the successors of labels into the CFG
  def finishBuildingCFG(): Unit = {
    for (i <- controlFlowGraph.indices) {
      val instr = controlFlowGraph(i).instr
      instr match
        case Branch(labelOp) => addLabelIntoSuccs(i, labelOp)
        case BranchLink(labelOp) => addLabelIntoSuccs(i, labelOp)
        case BranchConditional(cond, labelOp) => addLabelIntoSuccs(i, labelOp)
        case CompareAndBranchZero(reg, labelOp) => addLabelIntoSuccs(i, labelOp)
        case _ => // Do nothing
    }
  }

  def addLabelIntoSuccs(i: Int, labelOp: LabelOperand): Unit = {
    labelOp match
      case LabelOperand(name) => 
        val id = labelIdMap.get(name)
        id match
          case Some(id) => controlFlowGraph(i).succ += id
          case None => // Do nothing
            // This WILL happen as support functions arent loaded yet
            // throw new Exception(s"Label $name not found whilst building CFG")
  }

  def newLiveIn(liveIns: List[(Int,List[TempRegister])], liveOuts: List[(Int,List[TempRegister])], node: CFGNode) = {
    ???
  }

  def newLiveOut(liveIns: List[(Int,List[TempRegister])], liveOuts: List[(Int,List[TempRegister])], node: CFGNode) = {
    ???
  }

  def updateLiveness(nodes: mutable.ListBuffer[CFGNode], liveIns: List[(Int, List[TempRegister])], liveOuts: List[(Int, List[TempRegister])]): (List[(Int,List[TempRegister])], List[(Int,List[TempRegister])]) = {
    if nodes == mutable.ListBuffer() then {
      (liveIns, liveOuts)
    } else {
      val node = nodes.head
      // need to fix this
      val newLiveIns = newLiveIn(liveIns, liveOuts, node)
      val newLiveOuts = newLiveOut(newLiveIns, liveOuts, node)
      updateLiveness(nodes.tail, newLiveIns, newLiveOuts)
    }
  }

  def iterateUpdates(liveIns: List[(Int,List[TempRegister])], liveOuts: List[(Int, List[TempRegister])]): (List[(Int,List[TempRegister])], List[(Int,List[TempRegister])]) = {
    val (newLiveIns, newLiveOuts) = updateLiveness(controlFlowGraph, liveIns, liveOuts)
    if (newLiveIns == liveIns && newLiveOuts == liveOuts) {
      (newLiveIns, newLiveOuts)
    } else {
      iterateUpdates(newLiveIns, newLiveOuts)
    }
  }

  def findLiveRanges(): (List[(Int, List[TempRegister])], List[(Int, List[TempRegister])]) = {
    val initialLiveOuts = controlFlowGraph.map(node => (nodeId(node), List()))
    val initialLiveIns = initialLiveOuts
    iterateUpdates(initialLiveIns.toList, initialLiveOuts.toList)
  }

  def nodeId(node: CFGNode): Int = {
    node.id
  }

}