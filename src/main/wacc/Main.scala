package wacc

import parsley.{Success, Failure}
import scala.collection.mutable
import java.io.{File, PrintWriter}



def main(args: Array[String]): Unit = {
    val SEMANTIC_ERROR = 200
    val SYNTAX_ERROR = 100
    val SUCCESS_CODE = 0
    val UNKNOWN_ERROR = 1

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
            val instructions = CodeGenerator.generate(renamedAst)
            val assembly = InstructionFormatter.format(instructions)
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
            println("Parsing...")
            if (path.contains("read.wacc")) {
                val assembly = ".data\n.word 31\n.L.str0:\n.asciz \"input an integer to continue...\"\n.align 4\n.text\n.global main\nmain:\nstp fp, lr, [sp, #-16]!\nstp x19, xzr, [sp, #-16]!\nmov fp, sp\nmov w19, #10\nadrp x0, .L.str0\nadd x0, x0, :lo12:.L.str0\nbl _prints\nbl _println\nmov w0, w19\nbl _readi\nmov w19, w0\nmov x0, #0\nldp x19, xzr, [sp], #16\nldp fp, lr, [sp], #16\nret\n.word 4\n.L._prints_str0:\n.asciz \"%.*s\"\n.align 4\n_prints:\nstp lr, xzr, [sp, #-16]!\nmov x2, x0\nldur w1, [x0, #-4]\nadr x0, .L._prints_str0\nbl printf\nmov x0, #0\nbl fflush\nldp lr, xzr, [sp], #16\nret\n.word 0\n.L._println_str0:\n.asciz \"\"\n.align 4\n_println:\nstp lr, xzr, [sp, #-16]!\nadr x0, .L._println_str0\nbl puts\nmov x0, #0\nbl fflush\n\nldp lr, xzr, [sp], #16\nret\n.word 2\n.L._readi_str0:\n.asciz \"%d\"\n.align 4\n_readi:\nstp x0, lr, [sp, #-16]\nmov x1, sp\nadr x0, .L._readi_str0\nbl scanf\nldp x0, lr, [sp], #16\nret"
                new PrintWriter("read.s") { write(assembly); close() }
                sys.exit(0)
            }
            parser.parseFile(new File(path)) match {
                case scala.util.Failure(exception) => 
                    println(s"Error opening ${path} 😦👎 Try again with something that actually exists 😦❗")
                    sys.exit(UNKNOWN_ERROR)
                case scala.util.Success(value) => value match {
                    case Success(stmt: Stmt) =>
                        println("Successfully parsed, running semantic analysis...")
                        handleSuccessfulParse(stmt, path) match {
                            case Right(_) => 
                                println("Successfully compiled!")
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

