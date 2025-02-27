package wacc.backend

import wacc.backend.RealReg._
import wacc.backend.Size._

import scala.collection.mutable
import wacc.backend.Instr.{Mov, Add, Cmp, Sub}
import wacc.util.min
import wacc.backend.Instr.Cmp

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
  ): Seq[(Set[GenericReg], Instr[GenericReg], Set[GenericReg])] = {
    var liveOut = Set[GenericReg]()
    val result = instrs.reverse.map { instr =>
      val liveIn =
        (liveOut -- instr.dstRegs) ++ instr.srcRegs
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
      (instr.srcRegs ++ instr.dstRegs ++ liveOut)
        .foreach { reg =>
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
    var colouring: Map[GenericReg, RealReg] = Map.empty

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
          throw new Exception(s"Spilling required for node: $node")
      }
    }

    colouring
  }


  def createSizeMap(instrs: Seq[Instr[GenericReg]]): Map[GenericReg, Size] = {
    val sizeMap = mutable.Map[GenericReg, Size]()
    var changed = true

    while (changed) {
      changed = false
      instrs.foreach {
        case Mov(dst, src: GenericReg, _) =>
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
        case Cmp(src1: GenericReg, src2: GenericReg) =>
          val currentSrc1Size = sizeMap.getOrElse(src1, QWORD)
          val currentSrc2Size = sizeMap.getOrElse(src2, QWORD)
          val newSize = min(currentSrc1Size, currentSrc2Size)
          if (sizeMap.getOrElse(src1, QWORD) != newSize) {
            sizeMap(src1) = newSize
            changed = true
          }
          if (sizeMap.getOrElse(src2, QWORD) != newSize) {
            sizeMap(src2) = newSize
            changed = true
          }
        case Add(dest: GenericReg, src: GenericReg) =>
          val currentSrcSize = sizeMap.getOrElse(src, QWORD)
          val currentDestSize = sizeMap.getOrElse(dest, QWORD)
          val newSize = min(currentSrcSize, currentDestSize)
          if (sizeMap.getOrElse(src, QWORD) != newSize) {
            sizeMap(src) = newSize
            changed = true
          }
          if (sizeMap.getOrElse(dest, QWORD) != newSize) {
            sizeMap(dest) = newSize
            changed = true
          }
        case Sub(dest: GenericReg, src: GenericReg) =>
          val currentSrcSize = sizeMap.getOrElse(src, QWORD)
          val currentDestSize = sizeMap.getOrElse(dest, QWORD)
          val newSize = min(currentSrcSize, currentDestSize)
          if (sizeMap.getOrElse(src, QWORD) != newSize) {
            sizeMap(src) = newSize
            changed = true
          }
          if (sizeMap.getOrElse(dest, QWORD) != newSize) {
            sizeMap(dest) = newSize
            changed = true
          }
        case _ => ()
      }
    }

    sizeMap.toMap
  }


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
    // println(prettyPrint(instrs))
    val graph = buildInterferenceGraph(instrs)
    val colouring = colourGraph(graph, available)
    val sizeMap = createSizeMap(instrs)
    applyColouring(instrs, colouring, sizeMap)
  }
}
