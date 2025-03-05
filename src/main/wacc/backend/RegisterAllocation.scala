package wacc.backend

import wacc.backend.RealReg._
import wacc.backend.Size._
import wacc.backend.CFG._
import wacc.backend.Instr._
import wacc.util.min

import scala.collection.mutable
import wacc.backend.GenericReg.Generic


/** Extension method for the `Instr[GenericReg]` class that provides a method to
  * map instructions with generic registers to instructions with real registers.
  */
extension (instr: Instr[GenericReg]) {

  /** Maps the instruction's generic registers to real registers using the
    * provided function.
    *
    * @param f
    *   A function that maps a `GenericReg` to a `RealReg`.
    * @return
    *   An instruction with real registers.
    */
  def mapToRealReg(f: GenericReg => RealReg): Instr[RealReg] = {

    /** Maps an operand with generic registers to an operand with real
      * registers.
      *
      * @param op
      *   The operand with generic registers.
      * @return
      *   The operand with real registers.
      */
    def mapOperand(op: Operand[GenericReg]): Operand[RealReg] = op match {
      case reg: GenericReg                => f(reg)
      case Operand.Imm(value, _)          => Operand.Imm[RealReg](value)
      case mem: MemoryOperand[GenericReg] => mapMemoryOperand(mem)
      case _                              => op.asInstanceOf[Operand[RealReg]]
    }

    /** Maps a destination operand with generic registers to a destination
      * operand with real registers.
      *
      * @param dst
      *   The destination operand with generic registers.
      * @return
      *   The destination operand with real registers.
      */
    def mapDst(dst: Dst[GenericReg]): Dst[RealReg] = dst match {
      case reg: GenericReg => f(reg)
      case mem: MemoryOperand[GenericReg] =>
        mapMemoryOperand(mem).asInstanceOf[Dst[RealReg]]
    }

    /** Maps a memory operand with generic registers to a memory operand with
      * real registers.
      *
      * @param mem
      *   The memory operand with generic registers.
      * @return
      *   The memory operand with real registers.
      */
    def mapMemoryOperand(
        mem: MemoryOperand[GenericReg]
    ): MemoryOperand[RealReg] = mem match {
      case Operand.Memory(address) => Operand.Memory[RealReg](address)
      case Operand.MemoryLabel(label) =>
        Operand.MemoryLabel(label.asInstanceOf[Instr.Label[RealReg]])
      case Operand.MemoryBase(base, offset) =>
        Operand.MemoryBase(
          f(base.asInstanceOf[GenericReg]).forceSize(Size.QWORD),
          offset.map {
            case Left(imm)    => Left(Operand.Imm[RealReg](imm.value))
            case Right(label) => Right(label.asInstanceOf[Instr.Label[RealReg]])
          }
        )
      case Operand.MemoryBaseIndex(base, index, scale, offset) =>
        Operand.MemoryBaseIndex(
          f(base.asInstanceOf[GenericReg]).forceSize(Size.QWORD),
          f(index.asInstanceOf[GenericReg]).forceSize(Size.QWORD),
          Operand.Imm[RealReg](scale.value),
          offset.map {
            case Left(imm)    => Left(Operand.Imm[RealReg](imm.value))
            case Right(label) => Right(label.asInstanceOf[Instr.Label[RealReg]])
          }
        )
      case Operand.MType(inner) => Operand.MType(mapMemoryOperand(inner))
    }

    // Match and map the instruction based on its type
    instr match {
      case Instr.Mov(dest, src, force) =>
        val realDest = mapDst(dest)
        val realSrc = mapOperand(src)
        force match {
          case Some(s) => Instr.Mov(realDest.forceSize(s), realSrc)
          case None =>
            if (
              realDest.getSize > realSrc.getSize
              && realDest.getSize == Size.QWORD
            ) Instr.Mov(realDest.forceSize(Size.DWORD), realSrc)
            else Instr.Mov(realDest, realSrc)
        }
      case Instr.Push(src) => Instr.Push(mapOperand(src))
      case Instr.Pop(dest) => Instr.Pop(mapDst(dest))
      case Instr.Lea(dest, src) =>
        Instr.Lea(mapDst(dest), mapMemoryOperand(src))
      case Instr.Add(dest, src) =>
        Instr.Add(mapDst(dest), mapOperand(src))
      case Instr.Sub(dest, src) =>
        Instr.Sub(mapDst(dest), mapOperand(src))
      case Instr.IMul(dst, src) =>
        Instr.IMul(
          mapDst(dst),
          mapOperand(src)
        )
      case Instr.IDiv(src, dst) => Instr.IDiv(mapOperand(src), mapDst(dst))
      case Instr.And(dest, src) =>
        Instr.And(mapDst(dest), mapOperand(src))
      case Instr.Or(dest, src) =>
        Instr.Or(mapDst(dest), mapOperand(src))
      case Instr.Xor(dest, src) =>
        Instr.Xor(mapDst(dest), mapOperand(src))
      case Instr.Not(dest) => Instr.Not(mapDst(dest))
      case Instr.Neg(dest) => Instr.Neg(mapDst(dest))
      case Instr.Shl(dest, count) =>
        Instr.Shl(mapDst(dest), mapOperand(count))
      case Instr.Shr(dest, count) =>
        Instr.Shr(mapDst(dest), mapOperand(count))
      case Instr.Cmp(op1, op2)  => Instr.Cmp(mapOperand(op1), mapOperand(op2))
      case Instr.Test(op1, op2) => Instr.Test(mapOperand(op1), mapOperand(op2))
      case Instr.Sete(dest)     => Instr.Sete(mapDst(dest))
      case Instr.Setz(dest)     => Instr.Setz(mapDst(dest))
      case _                    => instr.asInstanceOf[Instr[RealReg]]
    }

  }
}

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

  /** Prints the interference graph to the console.
    */
  def printGraph(): Unit = {
    edges.foreach { case (reg, interferences) =>
      println(s"$reg interferes with: ${interferences.mkString(", ")}")
    }
  }
}

object RegisterAllocator {

  /** A sequence of available real registers for allocation.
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

  /** Computes the liveness information for each block in the control flow
    * graph.
    *
    * @param cfg
    *   The control flow graph.
    * @return
    *   A map where each key is a block ID and the value is a tuple containing:
    *   - The set of live-in registers for the block.
    *   - A sequence of tuples for each instruction in the block, where each
    *     tuple contains:
    *     - The set of live-in registers before the instruction.
    *     - The instruction itself.
    *     - The set of live-out registers after the instruction.
    *   - The set of live-out registers for the block.
    */
  def computeLiveness(cfg: ControlFlowGraph): Map[
    Int,
    (
        Set[GenericReg],
        Seq[(Set[GenericReg], Instr[GenericReg], Set[GenericReg])],
        Set[GenericReg]
    )
  ] = {
    var liveOut = cfg.blocks.keys.map(id => id -> Set[GenericReg]()).toMap
    var changed = true

    while (changed) {
      changed = false

      for (id <- cfg.blocks.keys.toSeq.sorted.reverse) {
        val block = cfg.blocks(id)
        val newOut = block.successors
          .flatMap(succId =>
            computeBlockLiveIn(cfg.blocks(succId), liveOut(succId))
          )
          .toSet

        if (newOut != liveOut(id)) {
          liveOut = liveOut.updated(id, newOut)
          changed = true
        }
      }
    }

    cfg.blocks.map { case (id, block) =>
      val blockLiveOut = liveOut(id)
      val blockLivenessInfo =
        computeBlockLiveness(block.instructions, blockLiveOut)
      val blockLiveIn =
        if (blockLivenessInfo.nonEmpty) blockLivenessInfo.head._1
        else Set[GenericReg]()

      id -> (blockLiveIn, blockLivenessInfo, blockLiveOut)
    }
  }

  /** Computes the live-in registers for a basic block given its live-out
    * registers.
    *
    * @param block
    *   The basic block.
    * @param blockLiveOut
    *   The set of live-out registers for the block.
    * @return
    *   The set of live-in registers for the block.
    */
  def computeBlockLiveIn(
      block: BasicBlock,
      blockLiveOut: Set[GenericReg]
  ): Set[GenericReg] = {
    var liveOut = blockLiveOut
    var liveIn = Set[GenericReg]()

    for (instr <- block.instructions.reverse) {
      liveIn = (liveOut -- instr.dstRegs) ++ instr.srcRegs
      liveOut = liveIn
    }

    liveIn
  }

  /** Computes the liveness information for each instruction in a block.
    *
    * @param instrs
    *   The sequence of instructions in the block.
    * @param initialLiveOut
    *   The initial set of live-out registers for the block.
    * @return
    *   A sequence of tuples for each instruction, where each tuple contains:
    *   - The set of live-in registers before the instruction.
    *   - The instruction itself.
    *   - The set of live-out registers after the instruction.
    */
  def computeBlockLiveness(
      instrs: Seq[Instr[GenericReg]],
      initialLiveOut: Set[GenericReg]
  ): Seq[(Set[GenericReg], Instr[GenericReg], Set[GenericReg])] = {
    var liveOut = initialLiveOut
    val result = instrs.reverse.map { instr =>
      val liveIn = (liveOut -- instr.dstRegs) ++ instr.srcRegs
      val liveTuple = (liveIn, instr, liveOut)
      liveOut = liveIn
      liveTuple
    }.reverse
    result
  }

  /** Builds an interference graph from the control flow graph.
    *
    * @param cfg
    *   The control flow graph.
    * @return
    *   The constructed interference graph.
    */
  def buildInterferenceGraph(cfg: ControlFlowGraph): InterferenceGraph = {
    val livenessInfo = computeLiveness(cfg)
    var graph = InterferenceGraph(Map.empty)

    for ((_, (_, blockLiveness, _)) <- livenessInfo) {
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

  /** Prints the coloured interference graph to the console.
    *
    * @param colouring
    *   The map of generic registers to real registers.
    */
  def printColouredGraph(colouring: Map[GenericReg, RealReg]): Unit = {
    colouring.foreach { case (genericReg, realReg) =>
      println(s"$genericReg -> $realReg")
    }
  }

  /** Creates a size map for the registers based on the instructions.
    *
    * @param instrs
    *   The sequence of instructions.
    * @return
    *   A map where each key is a generic register and the value is its size.
    */
  def createSizeMap(
      instrs: Seq[Instr[GenericReg]]
  ): (Seq[Instr[GenericReg]], Map[Integer, Size]) = {
    val sizeMap = mutable.Map[Integer, Size]()
    var changed = true

    def getter(reg: GenericReg): Size = reg match {
      case x: MappedGenericReg => reg.size
      case Generic(id, s) => sizeMap.getOrElse(id, s)
    }

    def add(x: GenericReg, size: Size): Boolean = x match {
      case x: Generic if (sizeMap.getOrElse(x.id, QWORD) != size) =>
        sizeMap(x.id) = size
        true
      case _ => false
    }

    var mod: Seq[Instr[GenericReg]] = instrs

    while (changed) {
      changed = false
      mod = mod.map {
        case Mov(dst, src: GenericReg, size) =>
          val newSize = size match {
            case Some(s) => s
            case _ =>
              val currentSrcSize = getter(src)
              val currentDstSize = dst match {
                case x: GenericReg => getter(x)
                case _             => dst.getSize
              }
              min(currentSrcSize, currentDstSize)
          }
          changed ||= add(src, newSize)
          src match {
            case _: Generic => Mov(dst, src.forceSize(newSize), size)
            case _          => Mov(dst, src, Some(newSize))
          }
        case Cmp(src1: GenericReg, src2: GenericReg) =>
          val currentSrc1Size = getter(src1)
          val currentSrc2Size = getter(src2)
          val newSize = min(currentSrc1Size, currentSrc2Size)
          changed ||= add(src1, newSize) || add(src2, newSize)
          Cmp(src1, src2)
        case Add(dest: GenericReg, src: GenericReg) =>
          val currentSrcSize = getter(src)
          val currentDestSize = getter(dest)
          val newSize = min(currentSrcSize, currentDestSize)
          changed ||= add(src, newSize) || add(dest, newSize)
          Add(dest, src)
        case Or(dest: GenericReg, src: GenericReg) =>
          val currentSrcSize = getter(src)
          val currentDestSize = getter(dest)
          val newSize = min(currentSrcSize, currentDestSize)
          changed ||= add(src, newSize) || add(dest, newSize)
          Or(dest, src)
        case And(dest: GenericReg, src: GenericReg) =>
          val currentSrcSize = getter(src)
          val currentDestSize = getter(dest)
          val newSize = min(currentSrcSize, currentDestSize)
          changed ||= add(src, newSize) || add(dest, newSize)
          And(dest, src)
        case Sub(dest: GenericReg, src: GenericReg) =>
          val currentSrcSize = getter(src)
          val currentDestSize = getter(dest)
          val newSize = min(currentSrcSize, currentDestSize)
          changed ||= add(src, newSize) || add(dest, newSize)
          Sub(dest, src)
        case IMul(dest: GenericReg, src: GenericReg) =>
          val currentSrcSize = getter(src)
          val currentDestSize = getter(dest)
          val newSize = min(currentSrcSize, currentDestSize)
          changed ||= add(src, newSize) || add(dest, newSize)
          IMul(dest, src)
        case x => x
      }
    }
    (mod, sizeMap.toMap)
  }

  /** Prints the size map to the console.
    *
    * @param sizeMap
    *   The map of generic registers to their sizes.
    */
  def printSizeMap(sizeMap: Map[Integer, Size]): Unit = {
    sizeMap.foreach { case (reg, size) =>
      println(s"$reg -> $size")
    }
  }

  /** Applies the register colouring to the instructions.
    *
    * @param instrs
    *   The sequence of instructions.
    * @param colouring
    *   The map of generic registers to real registers.
    * @param sizeMap
    *   The map of generic registers to their sizes.
    * @return
    *   A sequence of instructions with real registers.
    * @throws Exception
    *   if a register is not found in the colouring map.
    */
  def applyColouring(
      instrs: Seq[Instr[GenericReg]],
      colouring: Map[GenericReg, RealReg],
      sizeMap: Map[Integer, Size]
  ): Seq[Instr[RealReg]] = {

    // Ignore the size of the register if it is forced
    def getter(reg: GenericReg): RealReg = reg match {
      case x: MappedGenericReg => x.reg
      case Generic(id, s) =>
        colouring
          .collectFirst { case (Generic(k, s), v) if k == id => v.forceSize(s) }
          .getOrElse(
            throw new Exception(s"Register $reg not found in colouring")
          )
    }

    instrs.map {
      case x @ Lea(_, _) =>
        x.mapToRealReg {
          case x: MappedGenericReg => x.reg
          case reg                 => getter(reg)
        }
      case instr =>
        instr.mapToRealReg {
          case x: MappedGenericReg =>
            x.reg.forceSize(
              instr.forcedSize.getOrElse(getter(x).size)
            )
          case reg: Generic =>
            val res = getter(reg)
            res.forceSize(
              min(reg.size, instr.forcedSize.getOrElse(sizeMap.getOrElse(reg.id, QWORD)))
            )
        }
    }
  }

  /** Allocates registers for the given sequence of instructions.
    *
    * @param instrs
    *   The sequence of instructions with generic registers.
    * @return
    *   A sequence of instructions with real registers.
    */
  def allocateRegisters(instrs: Seq[Instr[GenericReg]]): Seq[Instr[RealReg]] = {
    // Remove redundant Mov instructions

    // println(prettyPrint(instrs))

    // println("Codegen complete")

    // val instrs2: Seq[Instr[GenericReg]] = instrs.filter {
    //   case Mov(dst, src, _) if dst.toAsm == src.toAsm => false
    //   case _                                          => true
    // }
    val cfg = CFG.buildCFG(instrs)
    // println("CFG constructed")
    // cfg.printCFG()
    val graph = buildInterferenceGraph(cfg)

    // println("Interference graph constructed")
    // graph.printGraph()
    val colouring = colourGraph(graph, available)
    // println("Graph coloured")
    // println()
    // printColouredGraph(colouring)
    val (instrs3, sizeMap) = createSizeMap(instrs)
    // println("Size map constructed")
    // printSizeMap(sizeMap)

    val coloured = applyColouring(instrs3, colouring, sizeMap)
    // println("Registers allocated")

    coloured.flatMap {
      case IMul(dest: RealReg, src: RealReg) =>
        var extras = Seq[Instr[RealReg]]()
        val d = dest.getSize match {
          case BYTE | WORD =>
            extras = extras :+ Mov(dest.forceSize(DWORD), dest)
            dest.forceSize(DWORD)
          case _ => dest
        }
        val s = src.getSize match {
          case BYTE | WORD =>
            extras = extras :+ Mov(src.forceSize(DWORD), src)
            src.forceSize(DWORD)
          case _ => src
        }
        extras :+ IMul(d, s)
      case x => Seq(x)
    }
  }
}
