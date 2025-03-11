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
}