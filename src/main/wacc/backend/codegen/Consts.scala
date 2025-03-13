package wacc

/* -- ARCHITECTURE SPECIFIC CONSTANTS -- */
val STACK_ALIGNMENT = 16  // 16-byte stack alignment
// In unscaled operations, there are 9-bits allocated to the immediate value field. 
// Since this is signed, the range seems quite small. But this is just for small offsets
val MIN_UNSCALED_OFFSET = -256
val MAX_UNSCALED_OFFSET = 255
// 12-bit immediate maximum value - in arm64 immediate offsets are encoded in a 12-bit field
// the actual address range depends upon the data size (this is calculated below)
val MAX_SCALED_IMM_MULTIPLIER = 4095  
val MAX_16BIT_IMMEDIATE = 65535 // 0xFFFF, maximum value for 16-bit immediate

val MAX_12BIT_IMMEDIATE = 4095
val MAX_RISCV_IMMEDIATE_WIDTH = 12

// max number in the .align instruction
val MAX_ALIGNMENT = 16 

val BIT_REG_PREFIX_32 = "W"
val BIT_REG_PREFIX_64 = "X"
