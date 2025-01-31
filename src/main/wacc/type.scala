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

def convertToSem(syn: SynType): Either[WACCError, SemType] = syn match {
    case SynInt => Right(IntType)
    case SynBool => Right(BoolType)
    case SynChar => Right(CharType)
    case SynString => Right(StringType)
    case SynArray(elem) => convertToSem(elem).map(wacc.ArrayType.apply)
    case SynPair(fst, snd) =>
        for {
            fstSem <- convertToSem(fst)
            sndSem <- convertToSem(snd)
        } yield PairType(fstSem, sndSem)
    case _ => Right(UnknownType) // Anything else is unkown (catches SynPairToken)
}
