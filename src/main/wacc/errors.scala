package wacc

import parsley.errors.ErrorBuilder
import parsley.errors.tokenextractors.SingleChar

class WACCErrorBuilder extends ErrorBuilder[WACCError] with SingleChar {

  override def build(pos: Position, source: Source, lines: ErrorInfoLines): WACCError = ???

  override def pos(line: Int, col: Int): Position = ???

  override def source(sourceName: Option[String]): Source = ???

  override def vanillaError(unexpected: UnexpectedLine, expected: ExpectedLine, reasons: Messages, line: LineInfo): ErrorInfoLines = ???

  override def specializedError(msgs: Messages, line: LineInfo): ErrorInfoLines = ???

  override def combineExpectedItems(alts: Set[Item]): ExpectedItems = ???

  override def combineMessages(alts: Seq[Message]): Messages = ???

  override def unexpected(item: Option[Item]): UnexpectedLine = ???

  override def expected(alts: ExpectedItems): ExpectedLine = ???

  override def reason(reason: String): Message = ???

  override def message(msg: String): Message = ???

  override def lineInfo(line: String, linesBefore: Seq[String], linesAfter: Seq[String], lineNum: Int, errorPointsAt: Int, errorWidth: Int): LineInfo = ???

  override val numLinesBefore: Int = ???

  override val numLinesAfter: Int = ???

  override def raw(item: String): Raw = ???

  override def named(item: String): Named = ???

  override val endOfInput: EndOfInput = ???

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

case class SemanticError(
    message: String,
    position: Position
) extends WACCError {
    def exitCode = 200
}
