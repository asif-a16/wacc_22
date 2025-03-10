package wacc.backend

import wacc.backend._
import wacc.backend.Operand._
import wacc.backend.RealReg.RBP

/** Represents an interference graph used for register allocation.
  *
  * @param edges
  *   A map where each key is a generic register and the value is a set of
  *   generic registers that interfere with the key register.
  */
case class InterferenceGraph(edges: Map[GenericReg, Set[GenericReg]]) {

  /** Adds an edge between two registers in the interference graph.
    *
    * @param a
    *   The first register.
    * @param b
    *   The second register.
    * @return
    *   A new InterferenceGraph with the added edge between registers a and b.
    */
  def addEdge(a: GenericReg, b: GenericReg): InterferenceGraph = {
    val updatedEdges = edges
      .updated(a, edges.getOrElse(a, Set()) + b)
      .updated(b, edges.getOrElse(b, Set()) + a)
    InterferenceGraph(updatedEdges)
  }
}

/** Builds an interference graph from the liveness info.
  *
  * @param liveness
  *   The liveness info
  * @return
  *   The constructed interference graph.
  */
def buildInterferenceGraph(liveness: Liveness): InterferenceGraph = {
  var graph = InterferenceGraph(Map.empty)

  for ((_, (_, blockLiveness, _)) <- liveness) {
    for ((liveIn, instr, liveOut) <- blockLiveness) {
      (instr.srcRegs ++ instr.dstRegs ++ liveOut)
        .foreach { reg =>
          if (!graph.edges.contains(reg))
            graph = graph.copy(edges = graph.edges + (reg -> Set()))
        }

      for (d <- instr.dstRegs; l <- liveOut if d != l) {
        graph = graph.addEdge(d, l)
      }
    }
  }
  graph
}

/** Colours the interference graph using the available registers.
  *
  * @param graph
  *   The interference graph.
  * @param availableRegs
  *   The sequence of available real registers.
  * @return
  *   A map where each key is a generic register and the value is the assigned
  *   real register.
  * @throws Exception
  *   if spilling is required for any node.
  */
def colourGraph(
    graph: InterferenceGraph,
    availableRegs: Seq[RealReg]
): (Map[GenericReg, Dst[RealReg]], Int) = {
  var colouring: Map[GenericReg, Dst[RealReg]] = Map.empty
  var numSpilled: Int = 0

  val nodesOrdered = graph.edges.keys
    .filterNot(_.isInstanceOf[MappedGenericReg])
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
        colouring = colouring.updated(node, MType(MemoryBase(RBP(), Imm(numSpilled * -8))))
        numSpilled += 1
        // var stackIndex: Int = 0
        // while (neighbourColors.contains(SpillReg(stackIndex))) {
        //   stackIndex += 1
        // }
        // colouring += (node -> SpillReg(stackIndex))
    }
  }

  (colouring, numSpilled * 8)
}
