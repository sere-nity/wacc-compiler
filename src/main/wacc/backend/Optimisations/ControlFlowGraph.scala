package wacc

import scala.collection.mutable

object ControlFlowGraph {

  case class CFGNode(id: Int, instr: Instruction, uses: mutable.Set[Register], defs: mutable.Set[Register], succ: mutable.ListBuffer[Int])

  private val controlFlowGraph = mutable.ListBuffer[CFGNode]()
  private val labelIdMap = mutable.Map[String, Int]()  

  def buildCFG(instrs: List[Instruction]): Unit = { 
    // Nvm will do a two pass approach assigning everything an id first
    // and storing ids of labels then second pass will build the CFG
    initialiseCFG(instrs)
    finishBuildingCFG()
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

  type Colouring = Map[Register, Register]
  type InterferenceGraph = Map[Register, Set[Register]]
  val theRealRegisters = List[Register](W19, W20, W21, W22, W23, W24, W25, W26, W27, W28)
  val temporaryRegisters = List[Register](T0, T1, T2, T3, T4, T5, T6, T7, T8, T9, T10)

  def findTemporaries(cfg: List[CFGNode]): List[Register] = {
    temporaryRegisters
  }
  
  def buildInterferenceGraph(cfg: List[CFGNode]): InterferenceGraph = {
    val (liveIns, liveOuts) = findLiveRanges(cfg)
    val temporaries = findTemporaries(cfg)
    temporaries.map(temp => (temp, buildInterferenceList(liveOuts, temp).distinct.toSet)).toMap
  }

  def buildInterferenceList(liveIns: List[(Int, List[Register])], temp: Register): List[Register] = {
    if (liveIns.isEmpty) {
      List()
    } else {
      val (id, liveList) = liveIns.head
      val liveInsTail = liveIns.tail
      if (liveList.contains(temp)) {
        liveList ++ buildInterferenceList(liveInsTail, temp)
      } else {
        buildInterferenceList(liveInsTail, temp)
      }
    }
  }

  def doesntInterfere(param: (Register, Register), ifg: InterferenceGraph): Boolean = {
    val (t, r) = param
    val potentialInterferences = ifg.getOrElse(t, Set())
    val actualInterferences = potentialInterferences.filter(_ == r)
    actualInterferences.isEmpty
  }
  
  def findColouring(cfg: List[CFGNode], ifg: InterferenceGraph): Colouring = {
    findColouringPrime(findTemporaries(cfg), ifg)
  }

  def updateIFG(ifg: InterferenceGraph, temp: Register, real: Register): InterferenceGraph = {
    // println(s"Updating IFG: replacing $temp with $real")
    ifg.map {
      case (t, rs) if t == temp => 
        // println(s"Replacing key $t with $real")
        (real, rs)
      case (r, ts) if ts.contains(temp) => 
        // println(s"Removing $temp from the set of $r")
        (r, ts - temp)
      case other => other
    }
  }

  def findColouringPrime(tempRegList: List[Register], ifg: InterferenceGraph): Colouring = {
    def helper(tempRegList: List[Register], ifg: InterferenceGraph, colouring: Colouring): Colouring = {
      if (tempRegList.isEmpty) {
        colouring
      } else {
        val t = tempRegList.head
        val ts = tempRegList.tail
        val possibleMappings = theRealRegisters.map(r => (t, r))
        val validMappings = possibleMappings.filter(doesntInterfere(_, ifg))
        if (validMappings.isEmpty) {
          throw new RuntimeException(s"No valid mappings found for temporary register $t")
        } else { 
          val (temp, real) = validMappings.head
          val newIfg = updateIFG(ifg, temp, real)
          helper(ts, newIfg, colouring) + (temp -> real)
        }
      }
    }
    helper(tempRegList, ifg, Map())
  }

  def replaceOperand(colouring: Colouring, operand: Operand): Operand = {
    operand match {
      case RegisterOperand(reg) => RegisterOperand(colouring.getOrElse(reg, reg))
      case _ => operand
    }
  }

  def replaceTemporaries(colouring: Colouring, instrs: List[Instruction]): List[Instruction] = {
    instrs.map {
      case StoreInstr(size, src, address, unscaled) => 
        StoreInstr(size, colouring.getOrElse(src, src), address, unscaled)
      case StorePair(reg1, reg2, base, offset, unscaled, preIndex) =>
        StorePair(colouring.getOrElse(reg1, reg1), colouring.getOrElse(reg2, reg2), base, offset, unscaled, preIndex)
      case LoadInstr(size, dest, address, unscaled) =>
        LoadInstr(size, colouring.getOrElse(dest, dest), address, unscaled)
      case LoadPair(reg1, reg2, base, offset, unscaled, preIndex) =>
        LoadPair(colouring.getOrElse(reg1, reg1), colouring.getOrElse(reg2, reg2), base, offset, unscaled, preIndex)
      case Move(size, dest, src) => 
        Move(size, colouring.getOrElse(dest, dest), replaceOperand(colouring, src))
      case SetAdrPC(dest, src) => 
        SetAdrPC(colouring.getOrElse(dest, dest), replaceOperand(colouring, src))
      case SetAdr(dest, src) => 
        SetAdr(colouring.getOrElse(dest, dest), replaceOperand(colouring, src))
      case CompareAndBranchZero(reg, label) => 
        CompareAndBranchZero(colouring.getOrElse(reg, reg), label)
      case AddInstr(size, dest, src1, src2) => 
        AddInstr(size, colouring.getOrElse(dest, dest), colouring.getOrElse(src1, src1), replaceOperand(colouring, src2))
      case Compare(size, reg1, src2) => 
        Compare(size, colouring.getOrElse(reg1, reg1), replaceOperand(colouring, src2))
      case CompareSet(size, dest, cond) => 
        CompareSet(size, colouring.getOrElse(dest, dest), cond)
      case CompareForMul(size, dest1, dest2, label) =>
        CompareForMul(size, colouring.getOrElse(dest1, dest1), colouring.getOrElse(dest2, dest2), label)
      case AddS(size, dest, src1, src2) => 
        AddS(size, colouring.getOrElse(dest, dest), colouring.getOrElse(src1, src1), replaceOperand(colouring, src2))
      case SubS(size, dest, src1, src2) => 
        SubS(size, colouring.getOrElse(dest, dest), colouring.getOrElse(src1, src1), replaceOperand(colouring, src2))
      case NegS(size, dest, src) => 
        NegS(size, colouring.getOrElse(dest, dest), replaceOperand(colouring, src))
      case SMul(size, dest, src1, src2) => 
        SMul(size, colouring.getOrElse(dest, dest), colouring.getOrElse(src1, src1), replaceOperand(colouring, src2))
      case StDiv(size, dest, src1, src2) => 
        StDiv(size, colouring.getOrElse(dest, dest), replaceOperand(colouring, src1), replaceOperand(colouring, src2))
      case MSub(size, des, div, src1, src2) => 
        MSub(size, colouring.getOrElse(des, des), colouring.getOrElse(div, div), replaceOperand(colouring, src1), replaceOperand(colouring, src2))
      case Test(size, cmp1, cmp2) => 
        Test(size, colouring.getOrElse(cmp1, cmp1), replaceOperand(colouring, cmp2))
      case Csel(size, dest, src1, src2, cond) => 
        Csel(size, colouring.getOrElse(dest, dest), colouring.getOrElse(src1, src1), colouring.getOrElse(src2, src2), cond)
      case SubInstr(size, dest, src1, src2) => 
        SubInstr(size, colouring.getOrElse(dest, dest), colouring.getOrElse(src1, src1), replaceOperand(colouring, src2))
      case Movz(size, dest, src) => 
        Movz(size, colouring.getOrElse(dest, dest), replaceOperand(colouring, src))
      case Movk(size, dest, src, shift) => 
        Movk(size, colouring.getOrElse(dest, dest), replaceOperand(colouring, src), shift)
      case instr => instr // Keep the instruction unchanged if it doesn't match any case
    }
  }

  def applyColouring(instrs: List[Instruction]): List[Instruction] = {
    buildCFG(instrs)
    val ifg = buildInterferenceGraph(controlFlowGraph.toList)
    val colouring = findColouring(controlFlowGraph.toList, ifg)
    println(s"Colouring: $colouring")
    replaceTemporaries(colouring, instrs)
  }
}