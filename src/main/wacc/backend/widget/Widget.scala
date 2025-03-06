package wacc.backend.widget

import wacc.backend.Instr
import wacc.backend.RealReg

trait Widget {
    val name: String
    def generate(): Seq[Instr[RealReg]]
    val dependencies: Seq[Widget] = Nil
}