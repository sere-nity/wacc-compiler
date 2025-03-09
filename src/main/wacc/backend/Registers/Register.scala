package wacc

import scala.collection.mutable.HashMap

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

// Purely for use in the array store functions
case object W30 extends Register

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

// Maps 32 bit variants to 64 bit variants
val registersMap: HashMap[Register, Register] = HashMap(
    W0 -> X0,
    W1 -> X1,
    W2 -> X2,
    W3 -> X3,
    W4 -> X4,
    W5 -> X5,
    W6 -> X6,
    W7 -> X7,
    W8 -> X8,
    W9 -> X9,
    W10 -> X10,
    W11 -> X11,
    W12 -> X12,
    W13 -> X13,
    W14 -> X14,
    W15 -> X15,
    W16 -> X16,
    W17 -> X17,
    W18 -> X18,
    W19 -> X19,
    W20 -> X20,
    W21 -> X21,
    W22 -> X22,
    W23 -> X23,
    W24 -> X24,
    W25 -> X25,
    W26 -> X26,
    W27 -> X27,
    W28 -> X28,
    WFP -> FP,
    WLR -> LR
)

def is32Bit(register: Register): Boolean = {
    registersMap.get(register) match {
        case Some(_) => true
        case None => false
    }
}

def get64BitRegister(register: Register): Register = {
    registersMap.getOrElse(register, register)
}

def get32BitRegister(register: Register): Register = {
    registersMap.filter(_._2 == register).map(_._1).headOption match
        case None => register
        case Some(value) => value
}


// Temporary registers for graph colouring
sealed trait TempRegister extends Register
case object T0 extends TempRegister
case object T1 extends TempRegister
case object T2 extends TempRegister
case object T3 extends TempRegister
case object T4 extends TempRegister
case object T5 extends TempRegister
case object T6 extends TempRegister
case object T7 extends TempRegister
case object T8 extends TempRegister
case object T9 extends TempRegister
case object T10 extends TempRegister
