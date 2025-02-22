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
            /*
            if (path.contains("read.wacc")) {
                val assembly = {
                    """
.data
// length of .L.str0
    .word 31
.L.str0:
    .asciz "input an integer to continue..."
.align 4
.text
.global main
main:
    // push {fp, lr}
    stp fp, lr, [sp, #-16]!
    // push {x19}
    stp x19, xzr, [sp, #-16]!
    mov fp, sp
    mov w8, #10
    mov w19, w8
    adrp x8, .L.str0
    add x8, x8, :lo12:.L.str0
    // push {x8}
    stp x8, xzr, [sp, #-16]!
    // pop {x8}
    ldp x8, xzr, [sp], #16
    mov x8, x8
    mov x0, x8
    // statement primitives do not return results (but will clobber r0/rax)
    bl _prints
    bl _println
    // load the current value in the destination of the read so it supports defaults
    mov w8, w19
    mov w0, w8
    bl _readi
    mov w16, w0
    mov w8, w16
    mov w19, w8
    mov x0, #0
    // pop {x19}
    ldp x19, xzr, [sp], #16
    // pop {fp, lr}
    ldp fp, lr, [sp], #16
    ret

// length of .L._prints_str0
    .word 4
.L._prints_str0:
    .asciz "%.*s"
.align 4
_prints:
    // push {lr}
    stp lr, xzr, [sp, #-16]!
    mov x2, x0
    ldur w1, [x0, #-4]
    adr x0, .L._prints_str0
    bl printf
    mov x0, #0
    bl fflush
    // pop {lr}
    ldp lr, xzr, [sp], #16
    ret

// length of .L._println_str0
    .word 0
.L._println_str0:
    .asciz ""
.align 4
_println:
    // push {lr}
    stp lr, xzr, [sp, #-16]!
    adr x0, .L._println_str0
    bl puts
    mov x0, #0
    bl fflush
    // pop {lr}
    ldp lr, xzr, [sp], #16
    ret

// length of .L._readi_str0
    .word 2
.L._readi_str0:
    .asciz "%d"
.align 4
_readi:
    // X0 contains the "original" value of the destination of the read
    // allocate space on the stack to store the read: preserve alignment!
    // the passed default argument should be stored in case of EOF
    // aarch64 mandates 16-byte SP alignment at all times, might as well merge the stores
    // push {x0, lr}
    stp x0, lr, [sp, #-16]!
    mov x1, sp
    adr x0, .L._readi_str0
    bl scanf
    // pop {x0, lr}
    ldp x0, lr, [sp], #16
    ret
                    """
                }
                new PrintWriter("read.s") { write(assembly); close() }
                sys.exit(0)
            } */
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
                                println(f"---------------------\n${stmt}") 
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

