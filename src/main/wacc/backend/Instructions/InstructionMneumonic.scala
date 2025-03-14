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
  def toString(mnemonic: InsMnem)(using gc: GlobalConfig.type): String = gc.architecture match
    case ARM64 =>
      mnemonic match {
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
    case RISCV64 =>
      mnemonic match {
        case STP => "sd" // This isn't an exact mapping; see formatPairOp for details
        case LDP => "ld" // ^
        case LDUR => "??? (LDUR)"   // Seems like none of these are actually used.
        case STUR => "??? (STUR)"   // See format[Store|Load]Instruction for implementations
        case STRB => "??? (STRB)"   // ^
        case STRH => "??? (STRH)"   // ^
        case STR => "??? (STR)"     // ^
        case LDRB => "??? (LDRB)"   // ^
        case LDRSB => "??? (LDRSB)" // ^
        case LDRH => "??? (LDRH)"   // ^
        case LDRSH => "??? (LDRSH)" // ^
        case LDR => "??? (LDR)"     // ^
        case MOV => "addi" // There is no dedicated move instruction in RISC-V. Moving between registers is accomplished by calling `addi` with immediate 0
        case MOVZ => "li"  // `li` is a RISC-V pseudoinstruction that can handle immediates over 12 bits in width. If we are loading immediates we use this
        case MOVK => "??? (MOVK)" // We handle MOVKs using a set of hardcoded instructions
        case ADRP => "auipc" // See below; `auipc` is seemingly identical to `adr`, but does some extra rounding and page shenanigans. XXX --- because this may be the source of some bugs.
        case ADR => "auipc" // This seems to be identical behaviour! Praise the lord
        case ADD => "add" // Direct equivalent. If it isn't, I would like to question the designers of RISC-V.
        case SUB => "sub" // ^
        case CMP => "??? (CMP)"     // The entire way RISC-V handles conditionals is different to ARM64.
        case CBZ => "??? (CBZ)"     // Instead of comparing, setting flags, then branching according to those flags,
        case CSET => "??? (CSET)"   //   RISC-V entails comparing and jumping in the same instruction.
        case ADDS => "??? (ADDS)"   // I don't think we use ADDS or SUBS anywhere in our compiler, but
        case SUBS => "??? (SUBS)"   //   if it's needed, it's going to be a pain in the arse to implement for RISC-V.
        case NEGS => "??? (NEGS)"   // ^
        case SMULL => "??? (SMULL)" // ^
        case SDIV => "??? (SDIV)"   // ^
        case MSUB => "??? (MSUB)"   // ^
        case TST => "??? (TST)"     // ^
        case CSEL => "??? (CSEL)"   // ^
        case BL => "jal" // While this is almost identical, RISC-V doesn't have the standard library linked by default and certain system calls must be done manually
        case B => "j" // Should be identical behaviour. Perhaps double check whether labels are handled in the same way
        case RET => "ret" // This is a pseudoinstruction that assembles to `jalr zero 0(ra)`
      }
}
