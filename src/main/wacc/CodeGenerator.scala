package wacc

import scala.collection.mutable

object CodeGenerator {
    private val instructions = mutable.ListBuffer[Instruction]()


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

        instructions.toList

    }

    private def generateStatement(stmt: Stmt): Unit = stmt match {
        case Exit(expr, _) => 
            generateExpression(expr)
            instructions += BranchLink("exit")
        case _ => // TODO: rest of statements 

    }

    private def generateExpression(expr: Expr): Unit = expr match {
        case IntLiter(value) => instructions += Move32(W0, ImmediateValue(value))
        case _ => // TODO: rest of expressions 
    }




    
}


