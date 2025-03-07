package wacc.backend

import wacc.backend.gen._
import wacc.backend.optimisation._

import wacc.frontend.ast.AST

/** Generates the code for the given AST.
  * @param ast
  *   The abstract syntax tree to generate code for.
  * @return
  *   A sequence of instructions representing the generated code.
  */
def codegen(ast: AST): Seq[Instr[RealReg]] = {
  given CodegenCtx()
  val instrs: Seq[Instr[GenericReg]] = codegenProgram(ast)
  val alloced: Seq[Instr[RealReg]] = RegisterAllocator.allocate(instrs)
  val optimisedInstrs = chain(alloced, PeepholeOptimisation())
  Linker.preamable ++ optimisedInstrs ++ Linker.epilogue
}

/** An abstract class representing an optimisation process for a sequence of
  * instructions.
  */
abstract class Optimisation {

  /** Optimises the given sequence of instructions.
    * @param instrs
    *   The sequence of instructions to optimise.
    * @return
    *   The optimised sequence of instructions.
    */
  def optimize(instrs: Seq[Instr[RealReg]]): Seq[Instr[RealReg]]
}

/** Chains a sequence of instructions through a series of optimisations.
  *
  * @param instrs
  *   The initial sequence of instructions to be optimised.
  * @param optimisations
  *   A variable number of optimisation functions to apply to the instructions.
  * @return
  *   A sequence of instructions after all optimisations have been applied.
  */
private def chain(
    instrs: Seq[Instr[RealReg]],
    optimisations: Optimisation*
): Seq[Instr[RealReg]] =
  optimisations.foldLeft(instrs)((is, o) => o.optimize(is))
