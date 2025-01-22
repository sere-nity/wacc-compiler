package wacc

import parsley.{Parsley, Result}
import parsley.expr.chain

import lexer.implicits.implicitSymbol
import lexer.{intLiter, fully}

object parser {
    def parse(input: String): Result[String, Int] = parser.parse(input)
    private val parser = fully(expr)
    
    private val add = (x: Int, y: Int) => x + y
    private val sub = (x: Int, y: Int) => x - y

    private lazy val expr: Parsley[Int] =
        chain.left1(intLiter | "(" ~> expr <~ ")")(
            ("+" as add) | ("-" as sub)
        )
}
