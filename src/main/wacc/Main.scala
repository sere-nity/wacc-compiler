package wacc

import parsley.{Success, Failure}

def main(args: Array[String]): Unit = {
    // println("hello WACC!")

    args.headOption match {
        // Note the return value of Parser.parse is an Either[WACCError, Stmt]
        case Some(path) => {
            // use os lib
            val source = io.Source.fromFile(path)
            val expr = source.getLines mkString "\n"
            source.close()
            println("parsing...")
            parser.parse(expr) match {
                case Success(ast) =>
                    println(s"Successfully parsed: $ast")
                    sys.exit(0)
                    println("exited with 0")
                case Failure(err: WACCError) =>
                    println("Parsing error:")
                    err match {
                        case SyntaxError(msg, _, _, _) =>
                            println(msg) 
                            sys.exit(100)
                        case SemanticError(msg, _) =>
                            println(msg)
                            sys.exit(200)
                    }
            }
        }
        case None =>
            println("please enter an expression")
            sys.exit(1)
    }
}
