package wacc

import parsley.errors.ErrorBuilder
import parsley.errors.tokenextractors.*

// we use SingleChar here as the token extractor as this is the ErrorBuilder's
// default functionality. (No need to override unexpectedToken)
class WACCErrorBuilder extends ErrorBuilder[WACCError] with SingleChar {

    // TYPE ALIASES
    type Position = wacc.Position
    type Source = String // Source is the file name i.e. "in.wacc"

    type ErrorInfoLines = WACCErrorLines // see below for custom wacc error line implementation

    type UnexpectedLine = Option[String] //Option returns some(String) or none - we don't need an unexpected line?
    type ExpectedLine = Set[String]
    type Messages = Set[String]   // These are the reasons at the bottom of the Error Message
    type LineInfo = WACCLineInfo

    type Item = String
    type EndOfInput = String
    type Raw = String 
    type Named = String
    type Message = String
    type ExpectedItems = Set[Item]



    // ---- CUSTOM TYPES ----------------------------------
    // A custom implementation of ErrorInfoLines which is the intermediate / internal representation of the error
    // (This is purely for the Error Builder but we map it to our custom Syntax and Semantic Errors)
    sealed trait WACCErrorLines

    case class VanillaErr(
        unexpected: UnexpectedLine,
        expected: ExpectedLine,
        reasons: Messages,
        line: LineInfo
    ) extends WACCErrorLines

    case class SpecializedErr(
        msgs: Messages,
        line: LineInfo
    ) extends WACCErrorLines

    case class WACCLineInfo(
        inputLine: String, 
        lineNum: Int, 
        colStart: Int,
        errorWidth: Int
    )

    // -------- Positions and Source --------------- 
    override def pos(line: Int, col: Int): wacc.Position = wacc.Position(line, col)
    override def source(sourceName: Option[String]): String =
        sourceName.getOrElse("<unknown source>")

    // ---------- Error Constructors -----------------
    override def vanillaError(
        unexpected: UnexpectedLine, 
        expected: ExpectedLine, 
        reasons: Messages, 
        line: LineInfo
    ): WACCErrorLines = VanillaErr(unexpected, expected, reasons, line) 

    override def specializedError(
        msgs: Messages, 
        line: LineInfo
    ): ErrorInfoLines = SpecializedErr(msgs, line)


    // --- ERROR BUILDER ----------------------------
    override def build(pos: Position, source: Source, lines: ErrorInfoLines): WACCError = lines match {
        // Pattern match on the ErrorInfoLines (the intermediate rep of the error)
        // Note before build is called, we would have called vanillaError or specialisedError
        case VanillaErr(unexpected, expected, reasons, line) =>
            val baseMsg = s"Syntax Error at line ${pos.line}, column ${pos.col} in ${source}"
            val unexpectedPart = unexpected.map(u => s"unexpected: ${u}").getOrElse("")
            val expectedPart = s"expected: ${expected.mkString(", ")}"
            val reasonsPart = if (reasons.nonEmpty) reasons.mkString("\n") else ""
            val sourceLine = s"  |    ${line.inputLine}"
            val caretLine = s"  |    ${" " * (line.colStart - 1)}${"^" * line.errorWidth}"
            
            // Combine all parts together.
            val finalMsg = List(baseMsg, unexpectedPart, expectedPart, reasonsPart, sourceLine, caretLine)
                            .filter(_.nonEmpty)
                            .mkString("\n")
            
            SyntaxError(
                message = finalMsg,
                position = pos,
                unexpected = unexpected,
                expected = expected,
            )
        case SpecializedErr(msgs, lineInfo) =>
            val baseMsg = s"Error at line ${pos.line}, column ${pos.col} in ${source}"
            val reasonsPart = if (msgs.nonEmpty) msgs.mkString("\n") else ""
            val finalMsg = List(baseMsg, reasonsPart)
                            .filter(_.nonEmpty)
                            .mkString("\n")
            SpecialSyntaxError(
                message = finalMsg,
                position = pos
            )
    }

    // ---------- functions for processing error components  -----------------
    override def combineExpectedItems(alts: Set[Item]): ExpectedItems = alts

    override def combineMessages(alts: Seq[Message]): Messages = alts.toSet

    override def unexpected(item: Option[Item]): UnexpectedLine = item

    override def expected(alts: ExpectedItems): ExpectedLine = alts

    // -- functions for error message formatting ----- 
    override def reason(reason: String): Message = reason
    override def message(msg: String): Message = msg

    override def lineInfo(
        line: String,
        linesBefore: Seq[String],
        linesAfter: Seq[String],
        lineNum: Int,
        errorPointsAt: Int,
        errorWidth: Int
    ): WACCLineInfo = WACCLineInfo(line, lineNum, errorPointsAt, errorWidth)

    // ---- Context Configuration ----- 
    override val numLinesBefore: Int = 0
    override val numLinesAfter: Int = 0

    // ----- Token Formating -----
    override def raw(item: String): Raw = item
    override def named(item: String): Named = item
    override val endOfInput: EndOfInput = "end of input"

}



sealed trait WACCError {
    def message: String
    def position: Position
    def exitCode: Int
}

case class Position(line: Int, col: Int)

case class SyntaxError(
    message: String,
    position: Position,
    unexpected: Option[String],
    expected: Set[String]
) extends WACCError {
    def exitCode = 100
}

case class SpecialSyntaxError(  
    message: String,
    position: Position
) extends WACCError {
    def exitCode = 100
}

case class SemanticError(
    message: String,
    position: Position
) extends WACCError {
    def exitCode = 200
}

// case class RuntimeError(
//     message: String,
//     position: Position
// ) extends WACCError {
//     def exitCode = 0
// }
