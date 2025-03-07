package wacc.decompiler.backend

import wacc.decompiler.frontend.DeInstr
import wacc.decompiler.backend.cfa.cfa

def decodegen(instrs: Seq[DeInstr]): Unit = {
  cfa(instrs)
}
