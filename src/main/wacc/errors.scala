package wacc

sealed trait WACCError {
    def message: String
    def position: Position
}

case class Position(line: Int, col: Int)

case class SyntaxError(
    message: String,
    position: Position,
    unexpected: Option[String],
    expected: Set[String]
) extends WACCError {
}

case class SpecialSyntaxError(  
    message: String,
    position: Position
) extends WACCError {
}

sealed trait SemanticErrorKind

case class TypeMismatch(expected: KnownType, found: KnownType) extends SemanticErrorKind
case class UndefinedVariable(name: String) extends SemanticErrorKind
case class RedefinedVariable(name: String) extends SemanticErrorKind
case class SpecialMessage(message: String) extends SemanticErrorKind
case class InvalidOperation(op: String, types: List[KnownType], reason: String, suggestion: Option[String]) extends SemanticErrorKind
// case class ScopingError(context: String) extends SemanticErrorKind


case class DetailedSemanticError(
    kind: SemanticErrorKind,
    position: Position
) extends WACCError {
    override def message: String = {
        val baseMsg = s"error at line ${position.line}, column ${position.col}:"
        val specificMsg = kind match {
            case TypeMismatch(expected, found) => 
                s"  Type mismatch: expected $expected but found $found"
            case UndefinedVariable(name) =>
                s"  Undefined variable: '$name' is not declared in this scope"
            case RedefinedVariable(name) =>
                s"  Variable '$name' is already declared in this scope"
            // Special Messages are Function Semantic Errors
            case SpecialMessage(message) => 
                s"  $message"
            case InvalidOperation(op, types, reason, suggestion) =>
                val baseMsg = s"  Invalid operation '$op' for types: ${types.mkString(", ")}"
                val reasonMsg = s"  Reason: $reason"
                val suggestionMsg = suggestion.map(s => s"  Suggestion: $s")
                List(baseMsg, reasonMsg, suggestionMsg).mkString("\n")
            // case ScopingError(ctx) =>
            //     s"  Scoping error: $ctx"
        }
        List(baseMsg, specificMsg).mkString("\n")
    }
}

case class SemanticError(
    message: String,
    position: Position
) extends WACCError {
}


