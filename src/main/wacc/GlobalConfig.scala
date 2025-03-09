package wacc

import wacc.GraphColouring.Colouring
import scala.compiletime.uninitialized

object GlobalConfig {
    var isOptimised: Boolean = false
    var colouring: Colouring = uninitialized
}