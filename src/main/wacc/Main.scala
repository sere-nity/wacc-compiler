package wacc

import parsley.{Success, Failure}
import scala.collection.mutable

def main(args: Array[String]): Unit = {
    args.headOption match {
        // Note the return value of Parser.parse is an Either[WACCError, Stmt]
        case Some(path) => {
            // use os lib
            val source = io.Source.fromFile(path)
            val expr = source.getLines mkString "\n"
            source.close()
            println("parsing...")
            parser.parse(expr) match {
                case Success(stmt: Stmt) =>
                    println("Successfully parsed, running semantic analysis...")
                    val ast = Program(List.empty, stmt)
                    Renamer.rename(ast).flatMap(renamedAst => {
                        // create type checker context 
                        val ctx = TypeCheckerCtx(
                            typeInfo = TypeInfo(),
                            errs = mutable.ListBuffer.empty[DetailedSemanticError]
                        )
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
                            println(s"Semantic error: ${err.message}")
                            sys.exit(200)
                    }
                case Failure(err: WACCError) =>
                    println("Parsing error:")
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
        case None =>
            println("please enter an expression")
            sys.exit(1)
    }
}
