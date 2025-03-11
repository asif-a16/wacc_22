package wacc.backend

import wacc.backend.gen._
import wacc.backend.optimisation._
import wacc.backend.Directive._

import wacc.frontend.ast.AST

/** Generates the code for the given AST.
  * @param ast
  *   The abstract syntax tree to generate code for.
  * @return
  *   A sequence of instructions representing the generated code.
  */
def codegen(ast: AST, o1: Boolean, o2: Boolean): Seq[Instr[RealReg]] = {

  val modAst = ast
  // val modAst = TailRecursionOptimisation().optimise(ast)

  given CodegenCtx()
  val instrs = codegenProgram(modAst)
  val cfg = buildCFG(instrs)

  val s1 = if (false) chain(instrs, CFAOptimisation(cfg)) else instrs
  val alloced = RegisterAllocator.allocate(cfg, s1)
  val s2 =
    if (o2)
      chain(
        alloced,
        PeepholeOptimisation()
      )
    else alloced

  preamable ++ s2 ++ epilogue
}

/** An abstract class representing an optimisation process for a sequence of
  * instructions.
  */
abstract class Optimisation[T <: Reg[T]] {

  /** Optimises the given sequence of instructions.
    * @param instrs
    *   The sequence of instructions to optimise.
    * @return
    *   The optimised sequence of instructions.
    */
  def optimise(instrs: Seq[Instr[T]]): Seq[Instr[T]]
}

/** Abstract class representing a pre-optimization phase. This class is a part
  * of the backend optimization process and operates on generic registers.
  */
abstract class PreOpt extends Optimisation[GenericReg]

/** Abstract class representing a post-optimization phase. This class is a part
  * of the backend optimization process and operates on real registers.
  */
abstract class PostOpt extends Optimisation[RealReg]

/** Chains a sequence of instructions through a series of optimisations.
  *
  * @param instrs
  *   The initial sequence of instructions to be optimised.
  * @param optimisations
  *   A variable number of optimisation functions to apply to the instructions.
  * @tparam T
  *   The type of register to optimise.
  * @return
  *   A sequence of instructions after all optimisations have been applied.
  */
private def chain[T <: Reg[T]](
    instrs: Seq[Instr[T]],
    optimisations: Optimisation[T]*
): Seq[Instr[T]] =
  optimisations.foldLeft(instrs)((is, o) => o.optimise(is))

/** Generates the preamble of the assembly code.
  * @param ctx
  *   The code generation context.
  * @return
  *   A sequence of instructions representing the preamble.
  */
private def preamable(using ctx: CodegenCtx): Seq[Instr[RealReg]] =
  Seq(
    IntelSyntax[RealReg]("noprefix"),
    Global[RealReg]("main"),
    Section[RealReg](".rodata")
  ) ++ ctx.generateStringPool() :+ Text()

/** Generates the epilogue of the assembly code, by collating all widgets.
  * @param ctx
  *   The code generation context.
  * @return
  *   A sequence of instructions representing the epilogue.
  */
private def epilogue(using ctx: CodegenCtx): Seq[Instr[RealReg]] =
  ctx.collectAllWidgets().flatMap(_.generate())
