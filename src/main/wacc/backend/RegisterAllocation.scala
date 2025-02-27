package wacc.backend

import wacc.backend.RealReg._
import wacc.backend.Size._
import wacc.util.min

type Edge = (GenericReg, Size)

/** Represents an interference graph used for register allocation.
  * @param edges
  *   A map from each register to the set of registers it interferes with.
  */
case class InterferenceGraph(edges: Map[Edge, Set[Edge]]) {

  /** Adds an edge between two registers in the interference graph.
    * @param a
    *   The first register.
    * @param b
    *   The second register.
    * @return
    *   A new interference graph with the added edge.
    */
  def addEdge(a: Edge, b: Edge): InterferenceGraph = {
    val updatedEdges = edges
      .updated(a, edges.getOrElse(a, Set()) + b)
      .updated(b, edges.getOrElse(b, Set()) + a)
    InterferenceGraph(updatedEdges)
  }
}

object RegisterAllocator {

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
    RBX(QWORD),
  )

  /** Computes the liveness information for a sequence of instructions.
    * @param instrs
    *   The sequence of instructions.
    * @return
    *   A sequence of tuples containing the live-in set, the instruction, and
    *   the live-out set.
    */
  def computeLiveness(
      instrs: Seq[Instr[GenericReg]]
  ): Seq[(Set[Edge], Instr[GenericReg], Set[Edge])] = {
    var liveOut = Set[Edge]()
    val result = instrs.reverse.map { instr =>
      val liveIn =
        (liveOut -- instr.dstRegs.map(_.asEdge)) ++ instr.srcRegs.map(_.asEdge)
      val liveTuple = (liveIn, instr, liveOut)
      liveOut = liveIn
      liveTuple
    }.reverse
    result
  }

  /** Builds the interference graph for a sequence of instructions.
    * @param instrs
    *   The sequence of instructions.
    * @return
    *   The interference graph.
    */
  def buildInterferenceGraph(
      instrs: Seq[Instr[GenericReg]]
  ): InterferenceGraph = {
    val livenessInfo = computeLiveness(instrs)
    var graph = InterferenceGraph(Map.empty)

    for ((liveIn, instr, liveOut) <- livenessInfo) {
      // Ensure all registers are in the graph with their sizes.
      (instr.srcRegs.map(_.asEdge) ++ instr.dstRegs.map(_.asEdge) ++ liveOut)
        .foreach { reg =>
          if (!graph.edges.contains(reg))
            graph = graph.copy(edges = graph.edges + (reg -> Set()))
        }

      // Add edges between each destination register and all registers live out.
      for (d <- instr.dstRegs.map(_.asEdge); l <- liveOut if d != l) {
        graph = graph.addEdge(d, l)
      }
    }
    graph
  }

  /** Greedy graph colouring with pre-coloring for Return registers.
    * @param graph
    *   The interference graph.
    * @param availableRegs
    *   List of registers available for allocation (the colours).
    * @return
    *   A mapping from each temporary (node) to a physical register.
    * @throws Exception
    *   if spilling is needed.
    */
  def colourGraph(
      graph: InterferenceGraph,
      availableRegs: Seq[RealReg]
  ): Map[(GenericReg, Size), RealReg] = {
    var colouring: Map[(GenericReg, Size), RealReg] = Map.empty

    val nodesOrdered = graph.edges.keys
      .filterNot(_._1.isInstanceOf[MappedGenericReg])
      .toList
      .sortBy(reg => -graph.edges(reg).size)

    for (node <- nodesOrdered) {
      val neighbourColors =
        graph.edges(node).flatMap(neighbour => colouring.get(neighbour))
      val available = availableRegs.filterNot(neighbourColors.contains)
      available.headOption match {
        case Some(color) =>
          colouring += (node -> color)
        case None =>
          throw new Exception(s"Spilling required for node: $node")
      }
    }

    colouring
  }

  /** Applies the register colouring to a sequence of instructions.
    * @param instrs
    *   The sequence of instructions.
    * @param colouring
    *   The register colouring.
    * @return
    *   A sequence of instructions with real registers.
    */
  def applyColouring(
      instrs: Seq[Instr[GenericReg]],
      colouring: Map[(GenericReg, Size), RealReg]
  ): Seq[Instr[RealReg]] = {
    var updatedColouring = colouring

    // Propagate sizes backwards through the instructions
    for (instr <- instrs.reverse) {
      for (reg <- instr.dstRegs) {
        for (src <- instr.srcRegs) {
          if (updatedColouring.contains(src.asEdge)) {
            val realReg = updatedColouring(src.asEdge)
            updatedColouring = updatedColouring.updated(
              src.asEdge,
              realReg.forceSize(min(realReg.size, reg.size))
            )
          }
        }
      }
    }

    val finalColoring = updatedColouring.map {
      case ((r, size), realR) => (r, realR)
    }

    // Apply the updated colouring to the instructions
    instrs.map { instr =>
      instr.mapToRealReg {
        case x: MappedGenericReg => x.reg
        case reg =>
          val res = finalColoring.getOrElse(
            reg,
            throw new Exception(s"Register $reg not found in colouring")
          )
          res.forceSize(instr.forcedSize.getOrElse(res.size))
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
    val graph = buildInterferenceGraph(instrs)
    val colouring = colourGraph(graph, available)
    applyColouring(instrs, colouring)
  }
}
