package wacc

import scala.collection.mutable

object CodeGenerator {
    private val instructions = mutable.ListBuffer[Instruction]()
    private val globalInstructions = mutable.ListBuffer[Instruction]()
    private var isRead = false
    private var isPrint = false
    private val data = mutable.ListBuffer[String]()


    def generate(program: Program): List[Instruction] = {

        // Generate code for the statement
        generateStatement(program.stmt)

        // clear any previous instructions
        globalInstructions.clear()

        // Generate program structure
        globalInstructions ++= List(
            DataSection(data.toList),
            Align(4),
            TextSection(),
            Global("main"),
            Label("main")
        )

        // Stack frame setup
        globalInstructions ++= List(
            StorePair(FP, LR, SP, -16, writeBack = true, postIncrement = false),
            Move64(FP, RegisterOperand(SP))
        )
        
        globalInstructions ++= instructions.toList

        // Stack frame cleanup and return
        globalInstructions ++= List(
            Move64(X0, ImmediateValue(0)),
            LoadPair(FP, LR, SP, 16, writeBack = false, postIncrement = true),
            ReturnInstr()
        )

        if (isPrint) {
            globalInstructions ++= List(
                PrintFunction()
            )
        }
        if (isRead) {
            globalInstructions ++= List(
                ReadFunction()
            )
        }

        globalInstructions.toList

    }

    private def generateStatement(stmt: Stmt): Unit = stmt match {
        case Skip() => // Do nothing
        case Create(valType, name, rval, _) => 
        case Assign(lhs, rhs, _) => 
        case Read(lval, _) =>
            isRead = true
            generateLValue(lval)
            instructions += BranchLink("_readi")
        case Free(expr, _) => 
        case Return(expr, _) => 
        case Exit(expr, _) => 
            generateExpression(expr)
            instructions += BranchLink("exit")
        case Print(expr) =>
            isPrint = true
            generateExpression(expr)
            instructions += BranchLink("_prints")
        case Println(expr) => 
        case If(cond, thenStmt, elseStmt, _) =>
        case While(cond, body, _) =>
        case Sequence(first, second) => 
            generateStatement(first)
            generateStatement(second)
        case _ => // TODO: rest of statements 

    }

    private def generateExpression(expr: Expr): Unit = expr match {
        case IntLiter(value) => instructions += Move32(W0, ImmediateValue(value))
        case StrLiter(value) => 
            data.append(value)
            val label = s".L.str${data.length-1}"
            instructions ++= List(
                SetAdrPC(X8, LabelOperand(label)),
                Add12(X8, X8, LabelOperand(s":lo12:$label")),
                StorePair(X8, XZR, SP, -16, writeBack = true, postIncrement = false),
                LoadPair(X8, XZR, SP, 16, writeBack = false, postIncrement = true),
                Move64(X8, RegisterOperand(X8)),
                Move64(X0, RegisterOperand(X8))
            )
        case _ => // TODO: rest of expressions 
    }

    private def generateLValue(lvalue: LValue): Unit = lvalue match {
        case IdentL(name, _) => 
        case ArrayElemL(name, index, _) =>
        case PairElem(fst, snd, _) => 
    }




    
}


