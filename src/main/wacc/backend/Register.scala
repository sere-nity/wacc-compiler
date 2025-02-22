package wacc

// INTERNAL PROGRAM REPRESENTATION OF REGISTERS
sealed trait Register

/* ARGUMENT REGISTERS 
   CALLER SAVED */
// 64-bit registers
case object X0 extends Register
case object X1 extends Register
case object X2 extends Register
case object X3 extends Register
case object X4 extends Register
case object X5 extends Register
case object X6 extends Register
case object X7 extends Register
// 32-bit variants
case object W0 extends Register
case object W1 extends Register
case object W2 extends Register
case object W3 extends Register
case object W4 extends Register
case object W5 extends Register
case object W6 extends Register
case object W7 extends Register

/* INDIRECT RESULTS REGISTER 
   CALLER SAVED */
case object X8 extends Register // Or Xr (not necessary for WACC since there are no structs)
                                // but this is for allocating structs on the stack 
case object W8 extends Register // 32-bit variant


/* GENERAL PURPOSE REGISTERS
    CALLER SAVED */
// 64-bit registers
case object X9 extends Register
case object X10 extends Register
case object X11 extends Register
case object X12 extends Register
case object X13 extends Register
case object X14 extends Register
case object X15 extends Register
// 32-bit variants
case object W9 extends Register
case object W10 extends Register
case object W11 extends Register
case object W12 extends Register
case object W13 extends Register
case object W14 extends Register
case object W15 extends Register

/* INTER PROCEDURAL SCRATCH REGISTERS */
// scratch registers - we don't care about their volatility. Stores temp values
case object X16 extends Register // or ip0
case object X17 extends Register // or ip1
// 32-bit variants
case object W16 extends Register
case object W17 extends Register

/* PLATFORM REGISTER */
// only reserved on MacOS and Windows. WACC runs on linux so can ignore for now
case object X18 extends Register 
// 32-bit variant
case object W18 extends Register

/* GENERAL PURPOSE REGISTERS
    CALLEE SAVED */
case object X19 extends Register
case object X20 extends Register
case object X21 extends Register
case object X22 extends Register
case object X23 extends Register
case object X24 extends Register
case object X25 extends Register
case object X26 extends Register
case object X27 extends Register
case object X28 extends Register
// 32-bit variants
case object W19 extends Register
case object W20 extends Register
case object W21 extends Register
case object W22 extends Register
case object W23 extends Register
case object W24 extends Register
case object W25 extends Register
case object W26 extends Register
case object W27 extends Register
case object W28 extends Register

// ----- SPECIAL REGISTERS  ---------------------------
/* FRAME POINTER */
// provides a frame of reference for the current function
case object FP extends Register // or x29
case object WFP extends Register // 32-bit variant

/* LINK REGISTER */
// a function's return addr is store here 
case object LR extends Register // or x30
case object WLR extends Register // 32-bit variant

/* STACK POINTER */
case object SP extends Register // or x31
// no 32-bit variant of SP

// TODO: do we need XZR? The zero register? Jamie didn't mention this
// Yee we do, its used in the reference compiler
case object XZR extends Register