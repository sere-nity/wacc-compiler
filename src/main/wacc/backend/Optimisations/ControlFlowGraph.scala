package wacc

import scala.collection.mutable

case class CFGNode(id: Int, instr: Instruction, uses: mutable.Set[Register], defs: mutable.Set[Register], succ: mutable.ListBuffer[Int])

object ControlFlowGraph {

  private val controlFlowGraph = mutable.ListBuffer[CFGNode]()
  private val labelIdMap = mutable.Map[String, Int]()  

  def buildCFG(instrs: List[Instruction]): List[CFGNode] = { 
    // Nvm will do a two pass approach assigning everything an id first
    // and storing ids of labels then second pass will build the CFG
    initialiseCFG(instrs)
    finishBuildingCFG()
    controlFlowGraph.toList
  }

  // nodeDefs -> list of temporaries which this instruction updates
  // nodeUses -> list of temporaries which this instruction reads
  // nodeSuccs -> list of nodes which might be executed next

  def initialiseCFG(instrs: List[Instruction]): Unit = {
    for (i <- instrs.indices) {
        val instr = instrs(i)
        val uses = mutable.Set[Register]()
        val defs = mutable.Set[Register]()
        val succ = mutable.ListBuffer[Int](i + 1)
        // MOST IMPORTANT PART for first pass
        instr match
          case Label(name) => 
            labelIdMap += (name -> i)
          case StoreInstr(_, src, address, _) =>
            uses += src
          case StorePair(reg1, reg2, base, _, _, _) =>
            uses += reg1
            uses += reg2
          case LoadInstr(_, dest, address, _) =>
            defs += dest
          case LoadPair(reg1, reg2, base, offset, _, _) =>
            defs += reg1
            defs += reg2
          case Move(_, dest, src) =>
            defs += dest
            addRegOperandToUses(uses, src)
          case SetAdrPC(dest, src) =>
            addRegOperandToUses(uses, src)
            defs += dest
          case SetAdr(dest, src) =>
            addRegOperandToUses(uses, src)
            defs += dest
          case CompareAndBranchZero(reg, _) =>
            uses += reg
          case AddInstr(_, dest, src1, src2) =>
            uses += src1
            addRegOperandToUses(uses, src2)
            defs += dest
          case Compare(_, reg1, src2) =>
            uses += reg1
            addRegOperandToUses(uses, src2)
          case CompareSet(_, dest, _) =>
            defs += dest
          case CompareForMul(_, reg1, src2, label) =>
            uses += reg1
            uses += src2
          case AddS(_, dest, src1, src2) =>
            uses += src1
            addRegOperandToUses(uses, src2)
            defs += dest
          case SubS(_, dest, src1, src2) =>
            uses += src1
            addRegOperandToUses(uses, src2)
            defs += dest
          case NegS(_, dest, src) =>
            addRegOperandToUses(uses, src)
            defs += dest
          case SMul(_, dest, src1, src2) =>
            uses += src1
            addRegOperandToUses(uses, src2)
            defs += dest
          case StDiv(_, dest, src1, src2) =>
            addRegOperandToUses(uses, src1)
            addRegOperandToUses(uses, src2)
            defs += dest
          case MSub(_, des, div, src1, src2) =>
            uses += div
            addRegOperandToUses(uses, src1)
            addRegOperandToUses(uses, src2)
            defs += des
          case Test(_, cmp1, cmp2) =>
            addRegOperandToUses(uses, cmp2)
            uses += cmp1
          case Csel(_, dest, src1, src2, _) =>
            uses += src1
            uses += src2
            defs += dest
          case SubInstr(_, dest, src1, src2) =>
            uses += src1
            addRegOperandToUses(uses, src2)
            defs += dest
          case Movz(_, dest, src) =>
            defs += dest
            addRegOperandToUses(uses, src)
          case Movk(_, dest, src, _) =>
            defs += dest
            addRegOperandToUses(uses, src)
          case _ => // Do nothing
        controlFlowGraph += CFGNode(i, instr, uses, defs, succ)
    }
  }

  def addRegOperandToUses(uses: mutable.Set[Register], operand: Operand): Unit = {
    operand match
      case RegisterOperand(reg) => uses += reg
      case _ => // Do nothing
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

  def newLiveIn(liveIns: List[(Int,List[Register])], liveOuts: List[(Int,List[Register])], node: CFGNode): List[Register] = {
    val nodeId = node.id
    val liveOutsOf = liveOuts.find(_._1 == nodeId).map(_._2).getOrElse(List())
    (node.uses.toList ++ liveOutsOf).filterNot(node.defs.contains).distinct
  }

  def newLiveOut(liveIns: List[(Int,List[Register])], liveOuts: List[(Int,List[Register])], node: CFGNode): List[Register] = {
    // distinct flatmap of all the liveIns of the successors of this node
    node.succ.flatMap{ succId => 
      liveIns.find(_._1 == succId).map(_._2).getOrElse(List())
    }.distinct.toList  
  }

  def updateLiveness(nodes: List[CFGNode], liveIns: List[(Int, List[Register])], liveOuts: List[(Int, List[Register])]): (List[(Int,List[Register])], List[(Int,List[Register])]) = {
    if (nodes.isEmpty) {
      (liveIns, liveOuts)
    } else {
      val node = nodes.head
      val newLiveIns = liveIns.map {
        case (id, _) if (id == node.id) => (id, newLiveIn(liveIns, liveOuts, node))
        case other => other
      }
      val newLiveOuts = liveOuts.map {
        case (id, _) if (id == node.id) => (id, newLiveOut(newLiveIns, liveOuts, node))
        case other => other
      }
      updateLiveness(nodes.tail, newLiveIns, newLiveOuts)
    }
  }

  def iterateUpdates(liveIns: List[(Int,List[Register])], liveOuts: List[(Int, List[Register])]): (List[(Int,List[Register])], List[(Int,List[Register])]) = {
    val (newLiveIns, newLiveOuts) = updateLiveness(controlFlowGraph.toList, liveIns, liveOuts)
    if (newLiveIns == liveIns && newLiveOuts == liveOuts) {
      (newLiveIns, newLiveOuts)
    } else {
      iterateUpdates(newLiveIns, newLiveOuts)
    }
  }

  def findLiveRanges(cfg: List[CFGNode]): (List[(Int, List[Register])], List[(Int, List[Register])]) = {
    val initialLiveOuts = cfg.map(node => (node.id, List()))
    val initialLiveIns = initialLiveOuts
    iterateUpdates(initialLiveIns.toList, initialLiveOuts.toList)
  }
}