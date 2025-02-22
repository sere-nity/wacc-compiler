package wacc

import scala.collection.mutable

object CodeGenerator {
    private val instructions = mutable.ListBuffer[Instruction]()
    private var isRead = false
    private var isPrint = false


    def generate(program: Program): List[Instruction] = {
        // clear any previous instructions
        instructions.clear()

        // Generate program structure
        instructions ++= List(
            DataSection(),
            Align(4),
            TextSection(),
            Global("main"),
            Label("main")
        )

        // Stack frame setup
        instructions ++= List(
            StorePair(FP, LR, SP, -16, writeBack = true, postIncrement = false),
            Move64(FP, RegisterOperand(SP))
        )

        // Generate code for the statement
        generateStatement(program.stmt)

        // Stack frame cleanup and return
        instructions ++= List(
            Move64(X0, ImmediateValue(0)),
            LoadPair(FP, LR, SP, 16, writeBack = false, postIncrement = true),
            ReturnInstr()
        )

        if (isPrint) {
            instructions ++= List(
                PrintFunction()
            )
        }
        if (isRead) {
            instructions ++= List(
                ReadFunction()
            )
        }

        instructions.toList

    }

    private def generateStatement(stmt: Stmt): Unit = stmt match {
        case Exit(expr, _) => 
            generateExpression(expr)
            instructions += BranchLink("exit")
        case Print(expr) =>
            isPrint = true
            generateExpression(expr)
            instructions += BranchLink("_prints")
        case Read(expr, _) =>
            isRead = true
            // generateExpression(expr)
            instructions += BranchLink("_readi")
        case Sequence(first, second) => 
            generateStatement(first)
            generateStatement(second)
        case Skip() => // Do nothing
        case _ => // TODO: rest of statements 

    }

    private def generateExpression(expr: Expr): Unit = expr match {
        case IntLiter(value) => instructions += Move32(W0, ImmediateValue(value))
        case StrLiter(value) => 
            
            instructions += Move64(W0, LabelOperand(value))
        case _ => // TODO: rest of expressions 
    }




    
}


