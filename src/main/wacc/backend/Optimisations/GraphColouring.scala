package wacc

object GraphColouring {
  
  type Colouring = Map[Register, Register]
  type InterferenceGraph = Map[Register, Set[Register]]
  val theRealRegisters = List[Register](W19, W20, W21, W22, W23, W24, W25, W26, W27, W28)
  val temporaryRegisters = List[Register](T0, T1, T2, T3, T4, T5, T6, T7, T8, T9, T10)

  def findTemporaries(cfg: List[CFGNode]): List[Register] = {
    temporaryRegisters
  }
  
  def buildInterferenceGraph(cfg: List[CFGNode]): InterferenceGraph = {
    val (liveIns, liveOuts) = ControlFlowGraph.findLiveRanges(cfg)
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
        (r, ts - temp + real)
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
          helper(ts, newIfg, colouring + (temp -> real))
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
    val cfg = ControlFlowGraph.buildCFG(instrs)
    val ifg = buildInterferenceGraph(cfg)
    println(s"Interference graph: $ifg")
    val colouring = findColouring(cfg, ifg)
    GlobalConfig.colouring = colouring
    println(s"Colouring: $colouring")
    replaceTemporaries(colouring, instrs)
  }
}
