package wacc.backend.widget

import wacc.backend.Instr
import wacc.backend.RealReg

trait Widget {
    def generate(): Seq[Instr[RealReg]]
    val dependencies: Seq[Widget] = Nil
}