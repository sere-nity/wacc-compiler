package wacc

import parsley.{Success, Failure}
import scala.collection.mutable
import java.io.File

def main(args: Array[String]): Unit = {
    args.headOption match {
        // Note the return value of Parser.parse is an Either[WACCError, Stmt]
        case Some(path) => {
            // use os lib
            println("Parsing...")
            parser.parseFile(new File(path)) match {
                case scala.util.Failure(exception) => throw exception;
                case scala.util.Success(value) => {
                    value match {
                        case Success(stmt: Stmt) =>
                            println("Successfully parsed, running semantic analysis...")
                            val ast = Program(List.empty, stmt)
                            Renamer.rename(ast).flatMap(renamedAst => {
                                // create type checker context 
                                val ctx = TypeCheckerCtx(
                                    typeInfo = TypeInfo(),
                                    errs = mutable.ListBuffer.empty[DetailedSemanticError]
                                )
                                // println(s"$renamedAst\n") // XXX DELETE ME ONCE DONE
                                ctx.registerAllFunctions(renamedAst.stmt)
                                // invoke type checking 
                                checkStmt(renamedAst.stmt)(using ctx)
                                if (ctx.errs.isEmpty) Right(())
                                // we are only retrieving the first semantic error in a list of errors
                                else Left(ctx.errs.head)
                            }) match {
                                case Right(_) =>
                                    println("Successfully compiled!")
                                    sys.exit(0)
                                case Left(err: WACCError) =>
                                    println(s"\n${Console.RED}Semantic error: ${Console.RESET}${err.message}")
                                    sys.exit(200)
                            }
                        case Failure(err: WACCError) =>
                            println()
                            println(s"${Console.RED}Parsing error:${Console.RESET}")
                            err match {
                                case SyntaxError(msg, _, _, _) =>
                                    println(msg) 
                                    sys.exit(100)
                                case SpecialSyntaxError(msg, _) =>
                                    println(msg)
                                    sys.exit(100)
                                // We should not be throwing Semantic errors from the error builder
                                case _ =>
                                    println("Unknown error")
                                    sys.exit(1)
                                // case RuntimeError(msg, _) =>
                                //     println(msg)
                                //     sys.exit(0)
                            }
                    }
                }
            }
        }
        case None =>
            println("please enter an expression")
            sys.exit(1)
    }
}
