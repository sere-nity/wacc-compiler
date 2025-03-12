package wacc

import parsley.{Success, Failure}
import scala.collection.mutable
import java.io.{File, PrintWriter}
import wacc.backend.codegen.CodeGenerator

def main(args: Array[String]): Unit = {
    val SEMANTIC_ERROR = 200
    val SYNTAX_ERROR = 100
    val SUCCESS_CODE = 0
    val UNKNOWN_ERROR = 1
    GlobalConfig.isPeepholeOptimised = args.contains("--peephole") || args.contains("-p")
    GlobalConfig.isGraphColoured = args.contains("--graphcolour") || args.contains("-gc")
    GlobalConfig.isOptimised = args.contains("--optimise") || args.contains("-o")
    GlobalConfig.architecture = if args.contains("--riscv") || args.contains("-r") then RISCV64 else ARM64
    if (GlobalConfig.isOptimised)
        GlobalConfig.isPeepholeOptimised = true
        GlobalConfig.isGraphColoured = true
    
    
    def handleSuccessfulParse(stmt: Stmt, path: String): Either[WACCError, Unit] = {
        val ast = Program(List.empty, stmt)
        
        for {
            renamedAst <- Renamer.rename(ast)
            _ <- typeCheck(renamedAst)
        } yield {
            // Extract just the filename from the full path
            val fileName = new File(path).getName
            // Create output file in root directory
            val outputFile = fileName.replaceAll("\\.wacc$", ".s")
            // Generate assembly code
            var instructions = CodeGenerator.generate(renamedAst)
            GlobalConfig.isGraphColoured = false
            if (GlobalConfig.isOptimised | GlobalConfig.isPeepholeOptimised) {
                instructions = Optimiser.optimise(instructions)
            }
            // Format assembly
            val assembly = InstructionFormatter.format(instructions)(using GlobalConfig)
            new PrintWriter(outputFile) { write(assembly); close() }
        }
    }

    def typeCheck(ast: Program): Either[WACCError, Unit] = {
        val ctx = TypeCheckerCtx(
            typeInfo = TypeInfo(),
            errs = mutable.ListBuffer.empty[DetailedSemanticError]
        )
        ctx.registerAllFunctions(ast.stmt)
        checkStmt(ast.stmt)(using ctx)
        
        if (ctx.errs.isEmpty) Right(())
        else Left(ctx.errs.head)
    }

    def handleParseError(err: WACCError): Nothing = {
        err match {
            case SyntaxError(msg, _, _, _) =>
                println(msg)
                sys.exit(SYNTAX_ERROR)
            case SpecialSyntaxError(msg, _) =>
                println(msg)
                sys.exit(SYNTAX_ERROR)
            case _ =>
                println("Unknown error")
                sys.exit(UNKNOWN_ERROR)
        }
    }

    args.headOption match {
        case Some(path) => {
            // println("Parsing...")
            parser.parseFile(new File(path)) match {
                case scala.util.Failure(exception) => 
                    println(s"Error opening ${path} 😦👎 Try again with something that actually exists 😦❗")
                    sys.exit(UNKNOWN_ERROR)
                case scala.util.Success(value) => value match {
                    case Success(stmt: Stmt) =>
                        // println("Successfully parsed, running semantic analysis...")
                        handleSuccessfulParse(stmt, path) match {
                            case Right(_) => 
                                // println("Successfully compiled!")
                                // println(f"---------------------\n${stmt}") 
                                sys.exit(SUCCESS_CODE)
                            case Left(err: WACCError) =>
                                println(s"\n${Console.RED}Semantic error: ${Console.RESET}${err.message}")
                                sys.exit(SEMANTIC_ERROR)
                        }
                    case Failure(err: WACCError) =>
                        println()
                        println(s"${Console.RED}Parsing error:${Console.RESET}")
                        handleParseError(err)
                }
            }
        }
        case None =>
            println("Please enter an expression")
            sys.exit(UNKNOWN_ERROR)
    }
}

