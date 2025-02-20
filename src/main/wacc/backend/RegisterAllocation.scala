package wacc.backend

import wacc.backend.RealReg._
import wacc.backend.GenericReg._

/** Represents an interference graph used for register allocation.
  * @param edges
  *   A map from each register to the set of registers it interferes with.
  */
case class InterferenceGraph(edges: Map[GenericReg, Set[GenericReg]]) {

  /** Adds an edge between two registers in the interference graph.
    * @param a
    *   The first register.
    * @param b
    *   The second register.
    * @return
    *   A new interference graph with the added edge.
    */
  def addEdge(a: GenericReg, b: GenericReg): InterferenceGraph = {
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
    RBX,
    RCX,
    RSI,
    RDI,
    R8,
    R9,
    R10,
    R11,
    R12,
    R13,
    R14,
    R15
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
  ): Seq[(Set[GenericReg], Instr[GenericReg], Set[GenericReg])] = {
    var liveOut = Set[GenericReg]()
    val result = instrs.reverse.map { instr =>
      val liveIn = (liveOut -- instr.dstRegs) ++ instr.srcRegs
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
      // Ensure all registers are in the graph.
      (instr.srcRegs ++ instr.dstRegs ++ liveOut).foreach { reg =>
        if (!graph.edges.contains(reg))
          graph = graph.copy(edges = graph.edges + (reg -> Set()))
      }

      // Add edges between each destination register and all registers live out.
      for (d <- instr.dstRegs; l <- liveOut if d != l) {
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
  ): Map[GenericReg, RealReg] = {
    // Start with an empty mapping.
    var colouring: Map[GenericReg, RealReg] = Map.empty

    // Order the remaining nodes by descending degree.
    val nodesOrdered = graph.edges.keys
      .filterNot(_.isInstanceOf[MappedGenericReg])
      .toList
      .sortBy(reg => -graph.edges(reg).size)

    for (node <- nodesOrdered) {
      // Determine which registers have already been used by neighbors.
      val neighbourColors =
        graph.edges(node).flatMap(neighbour => colouring.get(neighbour))
      // Filter available registers to those not used by neighbors.
      val available = availableRegs.filterNot(neighbourColors.contains)
      available.headOption match {
        case Some(color) =>
          colouring += (node -> color)
        case None =>
          // If no register is available, a spill is required.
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
      colouring: Map[GenericReg, RealReg]
  ): Seq[Instr[RealReg]] = {
    instrs.map { instr =>
      instr.mapToRealReg {
        case x: MappedGenericReg => x.realReg
        case reg =>
          colouring.getOrElse(
            reg,
            throw new Exception(s"Register $reg not found in colouring")
          )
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
