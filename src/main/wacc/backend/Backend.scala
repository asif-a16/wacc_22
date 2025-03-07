package wacc.backend

import wacc.backend.gen._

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
  val optimisedInstrs = PeepholeOptimisation.optimize(alloced)
  Linker.preamable ++ optimisedInstrs ++ Linker.epilogue
}
