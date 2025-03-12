package wacc

sealed trait InsMnem
object InsMnem {
  case object STP extends InsMnem
  case object LDP extends InsMnem
  case object LDUR extends InsMnem
  case object STUR extends InsMnem
  case object STRB extends InsMnem    
  case object STRH extends InsMnem
  case object STR extends InsMnem
  case object LDRB extends InsMnem
  case object LDRSB extends InsMnem
  case object LDRH extends InsMnem
  case object LDRSH extends InsMnem
  case object LDR extends InsMnem
  case object MOV extends InsMnem
  case object MOVZ extends InsMnem
  case object MOVK extends InsMnem
  case object ADRP extends InsMnem
  case object ADR extends InsMnem
  case object ADD extends InsMnem
  case object CMP extends InsMnem
  case object CBZ extends InsMnem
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
  case object SUB extends InsMnem
  
  // Convert mnemonic to ARM64 string representation
  def toArm64String(mnemonic: InsMnem): String = mnemonic match {
    case STP => "stp"
    case LDP => "ldp"
    case STR => "str"
    case STUR => "stur"
    case LDUR => "ldur"
    case STRB => "strb"
    case STRH => "strh"
    case LDR => "ldr"
    case LDRB => "ldrb"
    case LDRSB => "ldrsb"
    case LDRH => "ldrh"
    case LDRSH => "ldrsh"
    case MOV => "mov"
    case MOVZ => "movz"
    case MOVK => "movk"
    case ADRP => "adrp"
    case ADR => "adr"
    case ADD => "add"
    case CMP => "cmp"
    case CBZ => "cbz"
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
    case SUB => "sub"
  }

  def toRiscVString(mnemonic: InsMnem): String = mnemonic match {
    case STP => ??? // No single instruction exists.
    case LDP => ??? // ^ 
    case STR => ???
    case STUR => ???
    case LDUR => ???
    case STRB => ???
    case STRH => ???
    case LDR => ???
    case LDRB => ???
    case LDRSB => ???
    case LDRH => ???
    case LDRSH => ???
    case MOV => ???
    case MOVZ => ???
    case MOVK => ???
    case ADRP => ???
    case ADR => ???
    case ADD => ???
    case CMP => ???
    case CBZ => ???
    case CSET => ???
    case ADDS => ???
    case SUBS => ???
    case NEGS => ???
    case SMULL => ???
    case SDIV => ???
    case MSUB => ???
    case TST => ???
    case CSEL => ???
    case BL => ???
    case B => ???
    case RET => ???
    case SUB => ???
  }
}
