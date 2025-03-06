package wacc.backend.widget

import wacc.backend.Instr
import wacc.backend.RealReg

trait Widget {
    def generate(): Seq[Instr[RealReg]]
    def dependencies(): Seq[Widget] = Nil
}