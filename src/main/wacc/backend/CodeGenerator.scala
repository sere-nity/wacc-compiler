/*  
package wacc

import scala.collection.mutable

// TODO: GET RID OF ALL MAGIC NUMBERS!!!!!!!
object CodeGenerator {
    // oh also he was like why are `instructions` global inside the whole thing? they should be function specific so we need to do that
    private val instructions = mutable.ListBuffer[Instruction]() // use .empty here instead of dot brackets
    private val globalInstructions = mutable.ListBuffer[Instruction]()
    // he was like use sets? or something like that I dont remember aaaaa
    private var isRead = false
    private var isPrint = false
    private var isPrintLn = false
    private var overflowCheck = false
    private var badChar = false
    private var divZero = false
    private var labels = 0
    private var malloc = false
    private var outOfBounds = false
    private var intArrStore = false
    private var charBoolArrStore = false
    private var strArrStore = false
    private var intArrLoad = false
    private var charBoolArrLoad = false
    private var strArrLoad = false
    private val data = mutable.ListBuffer[String]()
    private val printTypes = mutable.Set[SemType]()
    private val readTypes = mutable.Set[SynType]()
    private val registerAllocator = new RegisterAllocator()
    private val functions = mutable.Map[String, mutable.ListBuffer[Instruction]]()


    def generate(program: Program): List[Instruction] = {

        // Generate code for the statement
        generateStatement(program.stmt)

        // clear any previous instructions
        globalInstructions.clear()

        // get list of used registers that need to be saved
        // note this list will be populated after calling generateStatement
        val usedRegisters = registerAllocator.getUsedRegisters()


        // Generate program structure
        globalInstructions ++= List(
            DataSection(data.toList),
            Align(4),
            TextSection(),
            Global("main"),
            Label("main"),
            StorePair(FP, LR, SP, -16, writeBack = true, postIncrement = false)
        )

        // Save all used callee-saved registers
        generateRegisterPairLoadStore(usedRegisters, isStore = true)
        

        // Set up frame pointer
        globalInstructions ++= List(
            Move(FP, RegisterOperand(SP))
        )
        
        // add main instructions
        globalInstructions ++= instructions.toList

        // Idk what this does. I think it just refreshes the result reg or something
        globalInstructions += Move(X0, ImmediateValue(0))

        // remove callee saved register IN REVERSE ORDER from the stack 
        generateRegisterPairLoadStore(usedRegisters.reverse, isStore = false)

        // Stack frame cleanup and return
        globalInstructions ++= List(
            LoadPair(FP, LR, SP, 16, writeBack = false, postIncrement = true),
            ReturnInstr()
        )

        // Adding all functions
        functions.foreach { 
            case (name, instrs) =>
                // Setup frame in function
                globalInstructions ++= List(
                    Label("wacc_"+name),
                    StorePair(FP, LR, SP, -16, writeBack = true, postIncrement = false),
                    Move(FP, RegisterOperand(SP))
                )
                globalInstructions ++= instrs.toList

                // Reset stack pointer, and do stack frame cleanup and return
                globalInstructions ++= List(
                    Comment("\'ere be dragons: this is 100% dead code, functions always end in returns!")
                )
        }
        if (overflowCheck) {
            globalInstructions ++= List(
                Overflow()
            )
            isPrint = true
        }
        if (isPrintLn) {
            globalInstructions ++= List(
                PrintFunction(printTypes.toList),
                PrintLnFunction()
            )
        } else if (isPrint) {
            globalInstructions ++= List(
                PrintFunction(printTypes.toList)
            )
        }
        if (isRead) {
            globalInstructions ++= List(
                ReadFunction(readTypes.toList)
            )
        }
        if (divZero) {
            globalInstructions ++= List(
                DivZeroError()
            )
        }
        if (badChar) {
            globalInstructions ++= List(
                BadChar()
            )
        }
        if (malloc) {
            globalInstructions ++= List(
                Malloc()
            )
        }
        if (outOfBounds) {
            globalInstructions ++= List(
                ArrayOutOfBounds()
            )
        }
        if (intArrStore) {
            globalInstructions ++= List(
                IntArrStore()
            )
        }
        if (charBoolArrStore) {
            globalInstructions ++= List(
                CharBoolArrStore()
            )
        }
        if (strArrStore) {
            globalInstructions ++= List(
                StrArrStore()
            )
        }
        if (intArrLoad) {
            globalInstructions ++= List(
                IntArrLoad()
            )
        }
        if (charBoolArrLoad) {
            globalInstructions ++= List(
                CharBoolArrLoad()
            )
        }
        if (strArrLoad) {
            globalInstructions ++= List(
                StrArrLoad()
            )
        }
        globalInstructions.toList

    }

    //     // Type-based decision for register width
    // def getRegisterForType(valType: SynType): Register = valType match {
    //     case SynInt | SynBool | SynChar => W8  // 32-bit or smaller
    //     case SynString | SynArray(_) => X8     // 64-bit pointer
    //     case _ => W8  // Default
    // }

    // def generateStore(reg: Register, base: Register, offset: Int, valType: SynType): Instruction = valType match {
    //     case SynChar | SynBool => StoreByte(reg, base, offset)
    //     case SynInt => Store(reg, base, offset)
    //     case SynString | SynArray(_) => Store(get64BitRegister(reg), base, offset)
    //     case _ => Store(reg, base, offset)
    // }

    // def generateLoad(dest: Register, base: Register, offset: Int, valType: SynType): Instruction = valType match {
    //     case SynChar => LoadByte(dest, base, offset)
    //     case SynBool => LoadByte(dest, base, offset)
    //     case SynInt => LoadUnscaled(dest, base, offset)
    //     case SynString | SynArray(_) => LoadUnscaled(get64BitRegister(dest), base, offset)
    //     case _ => LoadUnscaled(dest, base, offset)
    // }


    private def generateRegisterPairLoadStore(registers: List[Register], isStore: Boolean): Unit = {

        // Handle pairs of registers
        registers.grouped(2).toList.foreach { pair =>
            val (reg1, reg2) = pair match {
                case List(r1, r2) => (r1, r2)
                case List(r1) => (r1, XZR)
                case _ => throw new RuntimeException("Invalid register pair")
            }

             if (isStore) {
                // Store pairs with pre-decrement
                globalInstructions += StorePair(get64BitRegister(reg1), get64BitRegister(reg2), SP, -16, writeBack = true, postIncrement = false)
            } else {
                // Load pairs with post-increment
                globalInstructions += LoadPair(get64BitRegister(reg1), get64BitRegister(reg2), SP, 16, writeBack = false, postIncrement = true)
            }
        }

        // Handle any remaining single register with stur/ldur if needed
        if (registers.length % 2 == 1 && registers.length > 1) {
            val lastReg = registers.last
            if (isStore) {
                globalInstructions += StoreUnscaled(lastReg, SP, 16)
            } else {
                globalInstructions += LoadUnscaled(lastReg, SP, 16)
            }
        }

    }

    private def generateStatement(stmt: Stmt): Unit = stmt match {
        case Skip() => // Do nothing
        case Create(valType, name, rval, _) => 
            // generate code for right-hand value
            generateRValue(rval)// result will be in W0/X0
            // allocate register for the variable
            val reg = registerAllocator.allocateRegisterForVariable(name, valType)
            // move the result register to allocated register
            if (valType == SynString || valType == SynArray(SynInt) || valType == SynArray(SynChar) || valType == SynArray(SynBool) || valType == SynArray(SynString)) then {
                instructions += Move(get64BitRegister(reg), RegisterOperand(X8))
            } else {
                instructions += Move(reg, RegisterOperand(W8))
            }
        case Assign(lhs, rhs, _) => 
            val (valType, reg) = identifyLValue(lhs)
            val fromReg = generateRValue(rhs)
            if (valType == SynString) then {
                instructions += Move(get64BitRegister(reg), RegisterOperand(get64BitRegister(fromReg)))
            } else if valType == SynArray(SynInt) || valType == SynArray(SynChar) || valType == SynArray(SynBool) || valType == SynArray(SynString) then {
                rhs match
                    case PairElem(fst, snd, pos) => 
                    case ExprR(expr) => 
                        instructions += Move(X7, RegisterOperand(get64BitRegister(reg)))
                        expr match
                            // Remove duplication then abstract this code to something like
                            // recongiseType
                            // recogniseSize
                            // "_arrStore" + size
                            case IntLiter(value) => instructions+= BranchLink("_arrStore4")
                            case BoolLiter(value) =>instructions+= BranchLink("_arrStore1")
                            case CharLiter(value) => instructions+= BranchLink("_arrStore1")
                            case StrLiter(value) => instructions+= BranchLink("_arrStore8")
                            case Ident(name, _) => registerAllocator.getValTypeAndRegister(name)._1 match
                                case SynInt => instructions+= BranchLink("_arrStore4")
                                case SynBool => instructions+= BranchLink("_arrStore1")
                                case SynChar => instructions+= BranchLink("_arrStore1")
                                case SynString => instructions+= BranchLink("_arrStore8")
                                case _ => // Hmm not sure, can you have something that is NOT like a[0] = 1/'c'/true/"str"? - Tanish
                            case _ => // Hmm not sure, can you have something that is NOT like a[0] = 1/'c'/true/"str"? - Tanish
                    case ArrayLiterR(elems, pos) => 
                        instructions += Move(get64BitRegister(reg), RegisterOperand(get64BitRegister(fromReg)))
                    case NewPairR(fst, snd) =>
                    case CallR(func, args, pos) =>
            }
            else {
                instructions += Move(reg, RegisterOperand(fromReg))
            }
        case Read(lval, _) =>
            isRead = true
            val (valType, reg) = identifyLValue(lval)
            instructions += Move(W0, RegisterOperand(reg))
            addReadType(valType)
            instructions += Move(reg, RegisterOperand(W0))
        case Free(expr, _) => 
        case Return(expr, _) => 
            val reg = generateExpression(expr)
            instructions ++= List(
                Move(W0, RegisterOperand(reg)),
                Comment("reset the stack pointer, undoing any pushes: this is often unnecessary, but is cheap"),
                Move(SP, RegisterOperand(FP)),
                LoadPair(FP, LR, SP, 16, writeBack = false, postIncrement = true),
                ReturnInstr()
            )
        case Exit(expr, _) => 
            generateExpression(expr)
            instructions += BranchLink("exit")
        case Print(expr) =>
            isPrint = true
            generateExpression(expr)
            addPrintType(expr)
        case Println(expr) => 
            isPrintLn = true
            generateExpression(expr)
            addPrintType(expr)
            instructions += BranchLink("_println")
        case If(cond, thenStmt, elseStmt, _) =>
            val elseLabel = s".L${labels}"
            val endLabel = s".L${labels+1}"
            labels += 2
            val reg = generateExpression(cond)
            instructions ++= List(
                Move(reg, RegisterOperand(W8)),
                Compare(W8, ImmediateValue(0)),
                BranchConditional(Condition.eq, elseLabel)
            )
            generateStatement(thenStmt)
            instructions += Branch(endLabel)
            instructions += Label(elseLabel)
            generateStatement(elseStmt)
            instructions += Label(endLabel)
        case While(cond, body, _) =>
            val startLabel = s".L${labels}"
            val endLabel = s".L${labels+1}"
            labels += 2
            instructions += Label(startLabel)
            val reg = generateExpression(cond)
            instructions ++= List(
                Move(reg, RegisterOperand(W8)),
                Compare(W8, ImmediateValue(0)),
                BranchConditional(Condition.eq, endLabel)
            )
            generateStatement(body)
            instructions += Branch(startLabel)
            instructions += Label(endLabel)
        case Sequence(first, second) => 
            generateStatement(first)
            generateStatement(second)
        case Function(typex, name, params, body) => 
            val funcInstructions = mutable.ListBuffer[Instruction]()
            params.foreach { param =>
                registerAllocator.allocateRegisterForVariable(param.name, param.typex)
            }
            val prevInstructions = instructions
            instructions.clear()
            // generate instructions for function body
            body._1 match {
                case Some(value) => generateStatement(value)
                case None => // do nothing
            }
            // generate instructions for return statement
            generateStatement(body._2)

            // I know this is terrible, thank your Mr/Ms Refactorer for fixing :) Good luck
            funcInstructions ++= instructions
            instructions.clear()
            instructions ++= prevInstructions
            functions += (name -> funcInstructions)
        case Block(stmt) => 
            
    }

    private def generateExpression(expr: Expr): Register = expr match {
        case IntLiter(value) => 
            instructions ++= List(
                Move(W8, ImmediateValue(value)),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case BoolLiter(value) => 
            instructions ++= List( 
                Move(W8, ImmediateValue(if (value) 1 else 0)),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case CharLiter(value) =>
            instructions ++= List(
                Move(W8, ImmediateValue(value.toInt)),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case StrLiter(value) => 
            data.append(value)
            val label = s".L.str${data.length-1}"
            instructions ++= List(
                SetAdrPC(X8, LabelOperand(label)),
                // Magic strings remove
                AddInstr(X8, X8, LabelOperand(s":lo12:$label")),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move(X0, RegisterOperand(X8))
            )
            X8
        case Ident(name, _) =>
            val (valType, reg) = registerAllocator.getValTypeAndRegister(name)
            if (valType == SynString || valType == SynArray(SynInt) || valType == SynArray(SynChar) || valType == SynArray(SynBool) || valType == SynArray(SynString)) then {
                instructions += Move(X0, RegisterOperand(get64BitRegister(reg)))
            } else {
                instructions += Move(W0, RegisterOperand(reg))
            }
            reg

        /* To whoever's refactoring: The move operation at the end 
            of the following stuff MIGHT be redudant */
        // Okok so some indepth research later, we can move these statements
        // to BOTH print and println but we need to handle the case where its a
        // string literal. As then the move operation is with an X0, not W0
        // I cba to do that now so I'll leave it as is
        case Add(left, right, _) => 
            overflowCheck = true
            printTypes += StringType
            val reg1 = generateExpression(left)
            instructions ++= List(
                Move(W9, RegisterOperand(reg1)),
                StorePair(X9, XZR, SP, -16, writeBack = true, postIncrement = false)
            )
            val reg2 = generateExpression(right)
            instructions ++= List(
                LoadPair(X9, XZR, SP, 16, writeBack = false, postIncrement = true),
                AddS(W8, W9, RegisterOperand(reg2)),
                BranchConditional(Condition.vs, "_errOverflow"),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case Sub(left, right, _) =>
            overflowCheck = true
            printTypes += StringType
            val reg1 = generateExpression(left)
            instructions ++= List(
                Move(W9, RegisterOperand(reg1)),
                StorePair(X9, XZR, SP, -16, writeBack = true, postIncrement = false)
            )
            val reg2 = generateExpression(right)
            instructions ++= List(
                LoadPair(X9, XZR, SP, 16, writeBack = false, postIncrement = true),
                // Move64(reg2, RegisterOperand(W0)),
                SubS(W8, W9, RegisterOperand(reg2)),
                // magic strings remove
                BranchConditional(Condition.vs, "_errOverflow"),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case Mul(left, right, _) => 
            overflowCheck = true
            printTypes += StringType
            val reg1 = generateExpression(left)
            instructions ++= List(
                Move(W9, RegisterOperand(reg1)),
                StorePair(X9, XZR, SP, -16, writeBack = true, postIncrement = false)
            )
            val reg2 = generateExpression(right)
            instructions ++= List(
                LoadPair(X9, XZR, SP, 16, writeBack = false, postIncrement = true),
                // Move64(reg2, RegisterOperand(W0)),
                SMul(X8, W9, RegisterOperand(reg2)),
                CompareForMul(X8, W8, LabelOperand("sxtw")),
                BranchConditional(Condition.ne, "_errOverflow"),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case Div(left, right, _) => 
            divZero = true
            printTypes += StringType
            val reg1 = generateExpression(left)
            instructions ++= List(
                Move(W9, RegisterOperand(reg1)),
                StorePair(X9, XZR, SP, -16, writeBack = true, postIncrement = false)
            )
            val reg2 = generateExpression(right)
            instructions ++= List(
                Compare(reg2, ImmediateValue(0)),
                BranchConditional(Condition.eq, "_errDivZero"),
                LoadPair(X9, XZR, SP, 16, writeBack = false, postIncrement = true),
                StDiv(W8, RegisterOperand(W9), RegisterOperand(reg2)),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case Mod(left, right, _) => 
            divZero = true
            printTypes += StringType
            val reg1 = generateExpression(left)
            instructions ++= List(
                Move(W9, RegisterOperand(reg1)),
                StorePair(X9, XZR, SP, -16, writeBack = true, postIncrement = false)
            )
            val reg2 = generateExpression(right)
            instructions ++= List(
                Compare(reg2, ImmediateValue(0)),
                BranchConditional(Condition.eq, "_errDivZero"),
                LoadPair(X9, XZR, SP, 16, writeBack = false, postIncrement = true),
                StDiv(W17, RegisterOperand(W9), RegisterOperand(reg2)),
                MSub(W8, W17, RegisterOperand(reg2), RegisterOperand(W9)),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case GT(left, right, _) =>
            val reg1 = generateExpression(left)
            instructions += Move(reg1, RegisterOperand(W0))
            val reg2 = generateExpression(right)
            instructions ++= List(
                Move(reg2, RegisterOperand(W0)),
                Compare(reg1, RegisterOperand(reg2)),
                CompareSet(W8, Condition.gt),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case GTE(left, right, _) => 
            val reg1 = generateExpression(left)
            instructions += Move(reg1, RegisterOperand(W0))
            val reg2 = generateExpression(right)
            instructions ++= List(
                Move(reg2, RegisterOperand(W0)),
                Compare(reg1, RegisterOperand(reg2)),
                CompareSet(W8, Condition.ge),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case LT(left, right, _) =>
            val reg1 = generateExpression(left)
            instructions += Move(reg1, RegisterOperand(W0))
            val reg2 = generateExpression(right)
            instructions ++= List(
                Move(reg2, RegisterOperand(W0)),
                Compare(reg1, RegisterOperand(reg2)),
                CompareSet(W8, Condition.lt),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case LTE(left, right, _) =>
            val reg1 = generateExpression(left)
            instructions += Move(reg1, RegisterOperand(W0))
            val reg2 = generateExpression(right)
            instructions ++= List(
                Move(reg2, RegisterOperand(W0)),
                Compare(reg1, RegisterOperand(reg2)),
                CompareSet(W8, Condition.le),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case EQ(left, right, _) =>
            val reg1 = generateExpression(left)
            instructions += Move(reg1, RegisterOperand(W0))
            val reg2 = generateExpression(right)
            instructions ++= List(
                Move(reg2, RegisterOperand(W0)),
                Compare(reg1, RegisterOperand(reg2)),
                CompareSet(W8, Condition.eq),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case NEQ(left, right, _) =>
            val reg1 = generateExpression(left)
            instructions += Move(reg1, RegisterOperand(W0))
            val reg2 = generateExpression(right)
            instructions ++= List(
                Move(reg2, RegisterOperand(W0)),
                Compare(reg1, RegisterOperand(reg2)),
                CompareSet(W8, Condition.ne),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case And(left, right, _) => 
            val reg1 = generateExpression(left)
            instructions += Move(reg1, RegisterOperand(W0))
            val reg2 = generateExpression(right)
            instructions ++= List(
                Move(reg2, RegisterOperand(W0)),
                Compare(reg1, ImmediateValue(1)),
                BranchConditional(Condition.ne, s".L${labels}"),
                Compare(reg2, ImmediateValue(1)),
                Label(s".L${labels}"),
                CompareSet(W8, Condition.eq),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            )
            labels += 1
            W8
        case Or(left, right, _) => 
            val reg1 = generateExpression(left)
            instructions += Move(reg1, RegisterOperand(W0))
            val reg2 = generateExpression(right)
            instructions ++= List(
                Move(reg2, RegisterOperand(W0)),
                Compare(reg1, ImmediateValue(1)),
                BranchConditional(Condition.eq, s".L${labels}"),
                Compare(reg2, ImmediateValue(1)),
                Label(s".L${labels}"),
                CompareSet(W8, Condition.eq),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            )
            labels += 1
            W8
        case Not(expr, _) => 
            val reg = generateExpression(expr)
            instructions ++= List(
                Move(reg, RegisterOperand(W0)),
                Compare(reg, ImmediateValue(1)),
                CompareSet(W8, Condition.ne),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case Neg(expr, _) => 
            overflowCheck = true
            printTypes += StringType
            val reg = generateExpression(expr)
            instructions ++= List(
                Move(reg, RegisterOperand(W0)),
                NegS(W8, RegisterOperand(reg)),
                BranchConditional(Condition.vs, "_errOverflow"),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case Len(expr, _) =>
            // Havent handled the len arr[0][0] kind of case
            // Assuming len can only be called on arrays (not even strings) 
            instructions ++= List(
                LoadUnscaled(W8, get64BitRegister(generateExpression(expr)), -4),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case Ord(expr, _) =>
            generateExpression(expr)
        case Chr(expr, _) => 
            badChar = true
            val reg = generateExpression(expr)
            instructions ++= List(
                Move(W8, RegisterOperand(reg)),
                Test(W8, LabelOperand("#0xffffff80")),
                Csel(X1, X8, X1, Condition.ne),
                BranchConditional(Condition.ne, "_errBadChar"),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move(W0, RegisterOperand(W8))
            )
            W8
        case PairLiter(value) => X0
        case ArrayElem(ident, indices, _) => 
            outOfBounds = true
            var regW8: Register = W8
            var regW7: Register = W7
            val (valType, reg) = registerAllocator.getValTypeAndRegister(ident)
            val elem = valType match {
                case SynArray(elem) => elem
                case _ => throw new RuntimeException("Not an array")
            }
            elem match {
                case SynInt => 
                    intArrLoad = true
                case SynBool => 
                    charBoolArrLoad = true
                case SynString => 
                    strArrLoad = true
                    regW8 = get64BitRegister(regW8)
                    regW7 = get64BitRegister(regW7)
                case _ => // unreachable case; do nothing
            }
            val indexReg = generateExpression(indices.head)
            instructions ++= List(
                Move(W17, RegisterOperand(indexReg)),
                Move(X7, RegisterOperand(get64BitRegister(reg))),
                BranchLink("_arrLoad4"),
                Move(regW8, RegisterOperand(regW7)),
                Move(W0, RegisterOperand(W8))
            )
            W8

    }

    private def identifyLValue(lvalue: LValue): (SynType, Register) = lvalue match {
        case IdentL(name, _) => registerAllocator.getValTypeAndRegister(name)
        case ArrayElemL(name, index, _) => 
            outOfBounds = true
            val (valType, reg) = registerAllocator.getValTypeAndRegister(name)
            val elem = valType match {
                case SynArray(elem) => elem
                // unreachable case below
                case _ => throw new RuntimeException("Not an array")
            } 
            elem match
                case SynInt => intArrStore = true
                case SynBool => charBoolArrStore = true
                case SynChar => charBoolArrStore = true
                case SynString => strArrStore = true
                case _ => // unreachable case; do nothing
            // this is wrong/hacky, but i need to see why index is a list..? - Tanish
            val indexReg = generateExpression(index.head)
            instructions += Move(W17, RegisterOperand(indexReg))
            (valType, reg)
        // TODO - Below cases are not implemented yet
        case PairElem(fst, snd, _) => (SynInt, X0)
    }

    private def addPrintType(expr: Expr): Unit = expr match {
        // of course abstract all this
        case IntLiter(_) => 
            printTypes += IntType
            instructions += BranchLink("_printi")
        case BoolLiter(_) => 
            printTypes += BoolType
            instructions += BranchLink("_printb")
        case CharLiter(_) => 
            printTypes += CharType
            instructions += BranchLink("_printc")
        case StrLiter(_) => 
            printTypes += StringType
            instructions += BranchLink("_prints")
        case Ident(name, _) => 
            val (valType, _) = registerAllocator.variableMap(name)
            valType match {
                case SynInt => 
                    printTypes += IntType
                    instructions += BranchLink("_printi")
                case SynBool =>
                    printTypes += BoolType
                    instructions += BranchLink("_printb")
                case SynChar => 
                    printTypes += CharType
                    instructions += BranchLink("_printc")
                case SynString => 
                    printTypes += StringType
                    instructions += BranchLink("_prints")
                case SynArray(elem) => elem match {
                    case SynChar => 
                        // Megamind moment - Array of chars is a string :mindblown:
                        printTypes += StringType
                        instructions += BranchLink("_prints")
                    // This can only be bool, int, string, pair(?)
                    case _ => 
                        printTypes += PairType(UnknownType, UnknownType)
                        instructions += BranchLink("_printp")
                }
                case _ => // TODO: pair and pair token types
            }
        case Add(left, right, _) => 
            printTypes += IntType
            instructions += BranchLink("_printi")
        case Sub(left, right, _) => 
            printTypes += IntType
            instructions += BranchLink("_printi")
        case Mul(left, right, _) => 
            printTypes += IntType
            instructions += BranchLink("_printi")
        case Div(left, right, _) => 
            printTypes += IntType
            instructions += BranchLink("_printi")
        case Mod(left, right, _) =>
            printTypes += IntType
            instructions += BranchLink("_printi")
        case GT(left, right, _) => 
            printTypes += BoolType
            instructions += BranchLink("_printb")
        case GTE(left, right, _) => 
            printTypes += BoolType
            instructions += BranchLink("_printb")
        case LT(left, right, _) => 
            printTypes += BoolType
            instructions += BranchLink("_printb")
        case LTE(left, right, _) => 
            printTypes += BoolType
            instructions += BranchLink("_printb")
        case EQ(left, right, _) => 
            printTypes += BoolType
            instructions += BranchLink("_printb")
        case NEQ(left, right, _) => 
            printTypes += BoolType
            instructions += BranchLink("_printb")
        case And(left, right, _) => 
            printTypes += BoolType
            instructions += BranchLink("_printb")
        case Or(left, right, _) => 
            printTypes += BoolType
            instructions += BranchLink("_printb")
        case Not(expr, _) =>
            printTypes += BoolType
            instructions += BranchLink("_printb")
        case Neg(expr, _) =>
            printTypes += IntType
            instructions += BranchLink("_printi")
        case Len(expr, _) => 
            printTypes += IntType
            instructions += BranchLink("_printi")
        case Ord(expr, _) => 
            printTypes += IntType
            instructions += BranchLink("_printi")
        case Chr(expr, _) =>
            printTypes += CharType
            instructions += BranchLink("_printc")
        case ArrayElem(ident, indices, _) => 
            val (valType, _) = registerAllocator.variableMap(ident)
            val elem = valType match {
                case SynArray(elem) => elem
                case _ => throw new RuntimeException("Not an array")
            }
            elem match {
                case SynInt => 
                    printTypes += IntType
                    instructions += BranchLink("_printi")
                case SynBool => 
                    printTypes += BoolType
                    instructions += BranchLink("_printb")
                case SynChar => 
                    printTypes += CharType
                    instructions += BranchLink("_printc")
                case SynString => 
                    printTypes += StringType
                    instructions += BranchLink("_prints")
                case _ => // no other types supported in wacc
            }
        case PairLiter(value) => 
    }

    private def addReadType(valType: SynType): Unit = {
        readTypes += valType
        valType match {
            case SynInt => 
                instructions += BranchLink("_readi")
            case SynChar => 
                instructions += BranchLink("_readc")
            case _ => // Read only supports int and char
        }
    }

    private def generateRValue(rvalue: RValue): Register = rvalue match {
        case ExprR(expr) => generateExpression(expr)
        case ArrayLiterR(elems, _) => 
            // uhhhhh again, I cant remember what Jamie said for thissss
            malloc = true
            isPrint = true
            printTypes += StringType
            val length = elems.length
            val size = elems.headOption match {
                case Some(value) => value match {
                    case IntLiter(_) => 4
                    case CharLiter(_) => 1
                    case BoolLiter(_) => 1
                    case StrLiter(_) => 4
                    case _ => 0
                }
                case None => 0
            }
            instructions ++= List(
                Comment(s"${length} element array"),
                Move(W0, ImmediateValue((length * size) + 4)),
                BranchLink("_malloc"),
                Move(X16, RegisterOperand(X0)),
                Comment("array pointers are shifted forwards by 4 bytes (to account for size)"),
                AddInstr(X16, X16, ImmediateValue(4)),
                Move(W8, ImmediateValue(length)),
                StoreUnscaled(W8, X16, -4),
            )
            for ((elem, i) <- elems.zipWithIndex) {
                val reg = generateExpression(elem)
                instructions ++= List(
                    Move(W8, RegisterOperand(reg)),
                    Store(W8, X16, i * size)
                )
            }
            instructions += Move(X8, RegisterOperand(X16))
            X8
        case NewPairR(fst, snd) => X0
        case PairElem(fst, snd, _) => X0
        case CallR(funcName, args, _) => 
            instructions ++= List(
                BranchLink(s"wacc_$funcName"),
                Move(W16, RegisterOperand(W0)),
                Move(W0, RegisterOperand(W16))
            )
            W8
    }



    
}
*/