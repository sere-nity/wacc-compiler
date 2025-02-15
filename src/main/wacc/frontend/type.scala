package wacc

import parsley.generic

// Syntactic Type (parsed directly from source code)
sealed trait SynType
case object SynInt extends SynType
case object SynBool extends SynType
case object SynChar extends SynType
case object SynString extends SynType
case object SynPairToken extends SynType // represents the "pair" keyword in pair elements
case class SynArray(elem: SynType) extends SynType
case class SynPair(fst: SynType, snd: SynType) extends SynType


// PARSER BRIDGES
object SynArray extends generic.ParserBridge1[SynType, SynArray]
object SynPair extends generic.ParserBridge2[SynType, SynType, SynPair]

// Semantic Type (used in type checking)
sealed trait SemType
case object IntType extends SemType
case object BoolType extends SemType
case object CharType extends SemType
case object StringType extends SemType
case class ArrayType(elem: SemType) extends SemType
case class PairType(fst: SemType, snd: SemType) extends SemType
case object UnknownType extends SemType // For inference or placeholders

def convertToSem(syn: SynType): SemType = syn match {
    case SynInt => IntType
    case SynBool => BoolType
    case SynChar => CharType
    case SynString => StringType
    case SynArray(elem) => ArrayType(convertToSem(elem))
    case SynPair(fst, snd) => PairType(convertToSem(fst), convertToSem(snd))
    case _ => UnknownType // Anything else is unkown (catches SynPairToken)
}
