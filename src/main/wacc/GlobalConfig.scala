package wacc

import wacc.GraphColouring.Colouring
import scala.compiletime.uninitialized

sealed trait Architecture
case object ARM64 extends Architecture
case object RISCV64 extends Architecture 

object GlobalConfig {
    var isOptimised: Boolean = false
    var isPeepholeOptimised: Boolean = false
    var isGraphColoured: Boolean = false
    var colouring: Colouring = uninitialized
    var architecture: Architecture = ARM64

    // This is a pretty terrible hack. Ideally, this should be in its own object, completely separate from the GlobalConfig,
    // but for now, since this is accessible in every function, and it's a pain to have to do more refactoring, this variable
    // can be found here. If anyone wants to try refactoring this, it would make me very very happy.
    // `pcv` stands for "previously compared values". This is a rather unwieldy name given how frequently repeated it is in
    // the codebase, so the initialism is used here.
    var pcv: (Register, Operand) = (X0, RegisterOperand(X0))
}