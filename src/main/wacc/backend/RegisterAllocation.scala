package wacc.backend

import wacc.backend.GenericReg.Return
import wacc.backend.RealReg._
import wacc.backend.GenericReg.Remainder

case class InterferenceGraph(edges: Map[GenericReg, Set[GenericReg]]) {
  def addEdge(a: GenericReg, b: GenericReg): InterferenceGraph = {
    val updatedEdges = edges
      .updated(a, edges.getOrElse(a, Set()) + b)
      .updated(b, edges.getOrElse(b, Set()) + a)
    InterferenceGraph(updatedEdges)
  }
}

object RegisterAllocator {

  val available = Seq(
    RBX, RCX, RSI, RDI, R8, R9, R10, R11, R12, R13, R14, R15
  )

  def computeLiveness(instrs: Seq[Instr[GenericReg]]): Seq[(Set[GenericReg], Instr[GenericReg], Set[GenericReg])] = {
    var liveOut = Set[GenericReg]()
    val result = instrs.reverse.map { instr =>
      val liveIn = (liveOut -- instr.dstRegs) ++ instr.srcRegs
      val liveTuple = (liveIn, instr, liveOut)
      liveOut = liveIn
      liveTuple
    }.reverse
    result
  }

  def buildInterferenceGraph(instrs: Seq[Instr[GenericReg]]): InterferenceGraph = {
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

  /**
    * Greedy graph colouring with pre-coloring for Return registers.
    *
    * @param graph The interference graph.
    * @param availableRegs List of registers available for allocation (the colours).
    * @return A mapping from each temporary (node) to a physical register.
    * @throws Exception if spilling is needed.
    */
  def colourGraph(graph: InterferenceGraph, availableRegs: Seq[RealReg]): Map[GenericReg, RealReg] = {
    // Pre-color nodes that are of type Return to RAX.
    val precoloured: Map[GenericReg, RealReg] = graph.edges.keys.collect {
      case Return => (Return -> RAX)
      case Remainder => (Remainder -> RDX)
    }.toMap

    // Start with the precolored mapping.
    var colouring: Map[GenericReg, RealReg] = precoloured

    // Order the remaining nodes (those not already precolored) by descending degree.
    val nodesOrdered = graph.edges.keys.filterNot(colouring.contains).toList.sortBy(reg => -graph.edges(reg).size)

    for (node <- nodesOrdered) {
      // Determine which registers have already been used by neighbors.
      val neighbourColors = graph.edges(node).flatMap(neighbour => colouring.get(neighbour))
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

  def applyColouring(instrs: Seq[Instr[GenericReg]], colouring: Map[GenericReg, RealReg]): Seq[Instr[RealReg]] = {
    instrs.map { instr =>
      instr.mapToRealReg { reg =>
        colouring.getOrElse(reg, throw new Exception(s"Register $reg not found in colouring"))
      }
    }
  }

  /**
    * High-level function: given instructions and available registers,
    * compute the interference graph and perform register allocation.
    */
  def allocateRegisters(instrs: Seq[Instr[GenericReg]]): Seq[Instr[RealReg]] = {
    val graph = buildInterferenceGraph(instrs)
    val colouring = colourGraph(graph, available)
    applyColouring(instrs, colouring)
  }
}
