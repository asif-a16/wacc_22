package wacc.backend.gen

import wacc.backend._
import wacc.backend.Instr._
import wacc.backend.Operand._
import wacc.backend.GenericReg._

object CodegenSave {

  /** Generates a sequence of instructions to save and restore the state of the
    * given registers.
    *
    * This method creates a sequence of instructions that first saves the state
    * of the provided registers (`regs`) onto the stack, then includes the
    * provided inner instructions (`inner`), and finally restores the state of
    * the registers from the stack.
    *
    * @param regs
    *   A sequence of `GR` representing the registers to be saved and restored.
    * @param inner
    *   A sequence of `Instr[GR]` representing the inner instructions to be
    *   executed between the save and restore operations.
    * @param last
    *   The label to jump to when returning from the function.
    * @return
    *   A sequence of `Instr[GR]` representing the complete set of instructions
    *   including saving the registers, executing the inner instructions, and
    *   restoring the registers.
    */
  def codegenSaves(
      regs: Seq[GR],
      inner: Seq[Instr[GR]],
      last: Label[GR]
  )(using ctx: CodegenCtx): Seq[Instr[GR]] = {

    val instrs = List.newBuilder[Instr[GR]]
    if (regs.size == 1) {
      instrs += Push(regs.head)
    } else if (regs.size > 1) {
      val size = regs.foldLeft(0)((x, r) => x + r.size.size)
      instrs += Comment("Push used registers")
      instrs += Sub(StackPointer(), Imm(size))
      var curr = 0
      for (r <- regs) {
        instrs += Mov(
          MType(MemoryBase(StackPointer(), Imm(curr))),
          r
        )
        curr += r.size.size
      }
      instrs += Mov(BasePointer(), StackPointer(), Some(Size.QWORD))
    }
    instrs += Sub(StackPointer(), RSPOffset())
    // Extra label required for CFA optimisation
    instrs ++= inner :+ last
    if (regs.size == 1) {
      instrs += Pop(regs.head)
    } else if (regs.size > 1) {
      var curr = 0
      for (r <- regs) {
        instrs += Mov(
          r,
          MType(MemoryBase(StackPointer(), Imm(curr))),
          Some(Size.QWORD)
        )
        curr += r.size.size
      }
      instrs += Add(StackPointer(), Imm(curr))
      instrs += Add(StackPointer(), RSPOffset())
    }
    instrs.result
  }

  def codegenFullSaveAndLoadR11(
      regs: Seq[GR],
      inner: Seq[Instr[GR]]
  )(using ctx: CodegenCtx): Seq[Instr[GR]] = {
    val allInstrs = if (ctx.insideFunc) {
      codegenSaveToR11(regs) ++ inner ++ loadFromR11Saved(regs)
    } else {
      codegenSaveToR11(callerSavedGeneric.take(6)) ++ inner ++ loadFromR11Saved(
        callerSavedGeneric.take(6)
      )
    }
    allInstrs
  }

  def codegenSaveAndLoadAllCallerRegs(
      inner: Seq[Instr[GR]]
  )(using ctx: CodegenCtx): Seq[Instr[GR]] = {

    codegenSaveToR11(callerSavedGeneric) ++
      inner ++
      loadFromR11Saved(callerSavedGeneric)

  }

  def codegenSaveToR11(
      regs: Seq[GR]
  )(using ctx: CodegenCtx): Seq[Instr[GR]] = {

    val instrs = List.newBuilder[Instr[GR]]
    if (regs.size == 1) {
      instrs += Push(regs.head)
    } else if (regs.size > 1) {
      val size = regs.foldLeft(0)((x, r) => x + r.size.size)
      instrs += Comment("Save registers for the caller saved things")
      instrs += Sub(StackPointer(), Imm(size))
      var curr = 0
      for (r <- regs) {
        instrs += Mov(
          MType(MemoryBase(StackPointer(), Imm(curr))),
          r
        )
        curr += r.size.size
      }
    }

    if (ctx.insideFunc) {
      instrs += Comment(
        "Set up R11 as a temporary second base pointer for the caller saved things"
      )
      instrs += Mov(Temp11(), StackPointer(), Some(Size.QWORD))
    }

    instrs.result
  }

  def loadFromR11Saved(
      regs: Seq[GR]
  )(using ctx: CodegenCtx): Seq[Instr[GR]] = {

    val instrs = List.newBuilder[Instr[GR]]
    instrs += Comment("Pop/peek registers")
    if (regs.size == 1) {
      instrs += Pop(regs.head)
    } else if (regs.size > 1) {
      var curr = 0
      for (r <- regs) {
        instrs += Mov(
          r,
          MType(MemoryBase(StackPointer(), Imm(curr))),
          Some(Size.QWORD)
        )
        curr += r.size.size
      }
      instrs += Add(StackPointer(), Imm(curr))
    }
    instrs.result
  }
}
