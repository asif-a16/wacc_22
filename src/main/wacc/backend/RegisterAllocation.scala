package wacc.backend

import wacc.backend.RealReg._
import wacc.backend.Size._

import scala.collection.mutable
import wacc.backend.Instr.Mov
import wacc.util.min

class InterferenceGraph {
  // Each node represents a register
  val graph: mutable.Map[Reg[GenericReg], Set[Reg[GenericReg]]] = mutable.Map()

  // Adds an edge between two registers
  def addEdge(reg1: Reg[GenericReg], reg2: Reg[GenericReg]): Unit = {
    graph(reg1) = graph.getOrElse(reg1, Set()) + reg2
    graph(reg2) = graph.getOrElse(reg2, Set()) + reg1
  }

  // Checks if a register exists in the graph
  def contains(reg: Reg[GenericReg]): Boolean = graph.contains(reg)

  // Gets the neighbors (interfering registers) of a register
  def neighbors(reg: Reg[GenericReg]): Set[Reg[GenericReg]] =
    graph.getOrElse(reg, Set())

  // Print
  override def toString: String = {
    graph
      .map { case (reg, neighbors) =>
        s"$reg -> ${neighbors.mkString(", ")}"
      }
      .mkString("\n")
  }
}

object InterferenceGraphBuilder {
  // Build the interference graph from a list of instructions
  def buildInterferenceGraph(
      instructions: Seq[Instr[GenericReg]]
  ): InterferenceGraph = {
    val interferenceGraph = new InterferenceGraph()
    val liveRegisters = mutable.Set[Reg[GenericReg]]()

    // We process instructions from the last to the first to handle live ranges correctly
    for (instruction <- instructions.reverse) {
      // Remove the destination registers from the live set (they are killed by the current instruction)
      liveRegisters --= instruction.dstRegs

      // For each source register, if it's live, add an interference edge between it and the destination registers
      for (src <- instruction.srcRegs) {
        for (dst <- instruction.dstRegs) {
          if (liveRegisters.contains(src)) {
            interferenceGraph.addEdge(src, dst)
          }
        }
      }

      // After the instruction, add the destination registers to the live set
      liveRegisters ++= instruction.dstRegs
    }

    interferenceGraph
  }

  def assignRegisters(
      interferenceGraph: InterferenceGraph,
      availableRegs: Seq[RealReg]
  ): Map[GenericReg, RealReg] = {
    val registerAssignment = mutable.Map[GenericReg, RealReg]()
    val colorMap =
      mutable.Map[Reg[
        GenericReg
      ], Int]() // Keep track of color (register) assignments

    // Assign a color (register) to each node in the graph
    for (node <- interferenceGraph.graph.keys) {
      node match {
        case x: MappedGenericReg => // Skip pre-colored nodes
          registerAssignment(x) = x.reg
          colorMap(node) = node.hashCode
        case x: GenericReg =>
          val forbiddenColors =
            interferenceGraph.neighbors(node).flatMap(colorMap.get)
          val color = availableRegs
            .find(r => !forbiddenColors.contains(r.hashCode))
            .getOrElse(throw new Exception("Out of registers"))

          // Assign the color (register)
          colorMap(node) = color.hashCode
          registerAssignment(x) = color
      }
    }

    registerAssignment.toMap
  }
}

object RegisterAllocator {

  def createSizeMap(instrs: Seq[Instr[GenericReg]]): Map[GenericReg, Size] = {
    val sizeMap = mutable.Map[GenericReg, Size]()
    var changed = true

    while (changed) {
      changed = false
      instrs.foreach {
        case x@Mov(dst, src: GenericReg, _) =>
          val currentSrcSize = sizeMap.getOrElse(src, QWORD)
          val currentDstSize = dst match {
            case x: GenericReg => sizeMap.getOrElse(x, dst.getSize)
            case _ => dst.getSize
          }
          val newSize = min(currentSrcSize, currentDstSize)
          if (sizeMap.getOrElse(src, QWORD) != newSize) {
            sizeMap(src) = newSize
            changed = true
          }
        case _ => Seq()
      }
    }

    sizeMap.toMap
  }

  /** The list of available registers for allocation.
    */
  val available = Seq(
    R15(QWORD),
    R14(QWORD),
    R13(QWORD),
    R12(QWORD),
    R11(QWORD),
    R10(QWORD),
    R9(QWORD),
    R8(QWORD),
    RDI(QWORD),
    RSI(QWORD),
    RCX(QWORD),
    RBX(QWORD)
  )

  def applyColouring(
      instrs: Seq[Instr[GenericReg]],
      colouring: Map[GenericReg, RealReg],
      sizeMap: Map[GenericReg, Size]
  ): Seq[Instr[RealReg]] = {

    // Apply the updated colouring to the instructions
    instrs.map { instr =>
      instr.mapToRealReg {
        case x: MappedGenericReg => x.reg
        case reg =>
          val res = colouring.getOrElse(
            reg,
            throw new Exception(s"Register $reg not found in colouring")
          )
          res.forceSize(instr.forcedSize.getOrElse(sizeMap.getOrElse(reg, reg.size)))
      }
    }
  }

  /** High-level function: given instructions and available registers, compute
    * the interference graph and perform register allocation.
    * @param instrs
    *   The sequence of instructions.
    * @return
    *   A sequence of instructions with allocated registers.
    */
  def allocateRegisters(instrs: Seq[Instr[GenericReg]]): Seq[Instr[RealReg]] = {
    println(prettyPrint(instrs))
    val graph = InterferenceGraphBuilder.buildInterferenceGraph(instrs)
    val colouring = InterferenceGraphBuilder.assignRegisters(graph, available)
    println(colouring)
    val sizeMap = createSizeMap(instrs)
    applyColouring(instrs, colouring, sizeMap)
  }
}
