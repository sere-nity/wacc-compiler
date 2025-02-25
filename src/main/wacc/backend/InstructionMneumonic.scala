package wacc

sealed trait InsMnem
object InsMnem {
  case object STP extends InsMnem
  case object LDP extends InsMnem
  case object STR extends InsMnem
  case object STUR extends InsMnem
  case object LDUR extends InsMnem
  case object MOV extends InsMnem
  case object ADRP extends InsMnem
  case object ADD extends InsMnem
  case object CMP extends InsMnem
  case object CSET extends InsMnem
  case object ADDS extends InsMnem
  case object SUBS extends InsMnem
  case object NEGS extends InsMnem
  case object SMULL extends InsMnem
  case object SDIV extends InsMnem
  case object MSUB extends InsMnem
  case object TST extends InsMnem
  case object CSEL extends InsMnem
  case object BL extends InsMnem
  case object B extends InsMnem
  case object RET extends InsMnem
  
  // Convert mnemonic to string representation
  def toString(mnemonic: InsMnem): String = mnemonic match {
    case STP => "stp"
    case LDP => "ldp"
    case STR => "str"
    case STUR => "stur"
    case LDUR => "ldur"
    case MOV => "mov"
    case ADRP => "adrp"
    case ADD => "add"
    case CMP => "cmp"
    case CSET => "cset"
    case ADDS => "adds"
    case SUBS => "subs"
    case NEGS => "negs"
    case SMULL => "smull"
    case SDIV => "sdiv"
    case MSUB => "msub"
    case TST => "tst"
    case CSEL => "csel"
    case BL => "bl"
    case B => "b"
    case RET => "ret"
  }
}
