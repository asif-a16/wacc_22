package wacc.util

import scala.collection.mutable

object CFG {

  /** Represents a basic block in the control flow graph.
    *
    * @param id
    *   The unique identifier of the basic block.
    * @param instructions
    *   The sequence of instructions in the basic block.
    * @param successors
    *   The sequence of successor block IDs.
    * @param predecessors
    *   The sequence of predecessor block IDs.
    */
  case class BasicBlock[T](
      id: Int,
      instructions: Seq[T],
      successors: Seq[Int] = Seq(),
      predecessors: Seq[Int] = Seq()
  )

  /** Represents a control flow graph.
    *
    * @param blocks
    *   The map of block IDs to basic blocks.
    */
  case class ControlFlowGraph[T](blocks: Map[Int, BasicBlock[T]]) {

    /** Returns the entry block of the control flow graph.
      *
      * @return
      *   The entry basic block.
      */
    def entry: BasicBlock[T] = blocks(0)

    /** Returns the exit block of the control flow graph.
      *
      * @return
      *   The exit basic block.
      * @throws Exception
      *   if no exit block is found.
      */
    def exit: BasicBlock[T] = blocks.values
      .find(_.successors.isEmpty)
      .getOrElse(throw new Exception("No exit block found"))

    /** Finds back edges in the control flow graph.
      *
      * @return
      *   A set of tuples representing back edges.
      */
    def findBackEdges(): Set[(Int, Int)] = {
      val visited = mutable.Set[Int]()
      val finished = mutable.Set[Int]()
      val backEdges = mutable.Set[(Int, Int)]()

      /** Depth-first search to find back edges.
        *
        * @param node
        *   The current node being visited.
        */
      def dfs(node: Int): Unit = {
        visited += node
        for (succ <- blocks(node).successors) {
          if (visited.contains(succ) && !finished.contains(succ)) {
            backEdges += ((node, succ))
          } else if (!visited.contains(succ)) {
            dfs(succ)
          }
        }
        finished += node
      }

      dfs(entry.id)
      backEdges.toSet
    }

    /** Flattens the control flow graph (CFG) into a sequence of instructions.
      *
      * This method sorts the blocks by their keys, extracts the instructions
      * from each block, and concatenates them into a single sequence.
      *
      * @tparam T
      *   The type of the instructions.
      * @return
      *   A sequence of instructions in the order defined by the sorted blocks.
      */
    def flatten(): Seq[T] = {
      val sortedBlocks = blocks.toSeq.sortBy(_._1).map(_._2)
      sortedBlocks.flatMap(_.instructions)
    }

    /** Computes the dominators for each node in a control flow graph using the
      * Lengauer-Tarjan algorithm.
      *
      * @return
      *   A map where the keys are node identifiers (integers) and the values
      *   are sets of node identifiers representing the dominators of the key
      *   node.
      *
      * The algorithm initializes the dominator sets for each node to include
      * all nodes, except for the entry node which only includes itself. It then
      * iteratively updates the dominator sets by intersecting the dominator
      * sets of each node's predecessors and adding the node itself, until no
      * changes occur.
      */
    def computeDominators(): Map[Int, Set[Int]] = {
      val entry = blocks.keys.min
      var dominators = blocks.keys.map(n => n -> blocks.keys.toSet).toMap
      dominators = dominators.updated(entry, Set(entry))

      var changed = true
      while (changed) {
        changed = false
        for (node <- blocks.keys if node != entry) {
          val preds = blocks(node).predecessors.toSet
          if (preds.nonEmpty) {
            val newDoms = preds.map(dominators).reduce(_ intersect _) + node
            if (newDoms != dominators(node)) {
              dominators = dominators.updated(node, newDoms)
              changed = true
            }
          }
        }
      }
      dominators
    }

    /** Finds loops in a control flow graph (CFG) using dominator information.
      *
      * @param dominators
      *   A map where the key is a block ID and the value is a set of block IDs
      *   that dominate the key block.
      * @param isCall
      *   A function that returns true if an instruction is a call (this cannot
      *   be a loop).
      * @return
      *   A set of lists, where each inner list represents a loop in the CFG.
      */
    def findLoops(
        dominators: Map[Int, Set[Int]],
        isCall: T => Boolean
    ): Set[List[Int]] = {
      var loops = Set[List[Int]]()

      for ((blockId, block) <- blocks) {
        for (succ <- block.successors) {
          val lastInstr = block.instructions.lastOption
          lastInstr match {
            case Some(x) if isCall(x) =>
            case _ =>
              if (dominators(blockId).contains(succ)) {
                val loopBody = mutable.ListBuffer[Int](succ)

                val queue = mutable.Queue[Int](blockId)
                while (queue.nonEmpty) {
                  val current = queue.dequeue()
                  if (!loopBody.contains(current)) {
                    loopBody.addOne(current)
                    queue.enqueueAll(
                      blocks(current).predecessors.filterNot(loopBody.contains)
                    )
                  }
                }

                if (loopBody.forall(b => dominators(b).contains(succ))) {
                  loops += loopBody.result()
                }
              }
          }
        }
      }

      loops.toSet
    }

    /** Orders the blocks in a loop based on their dependencies.
      *
      * This method takes a list of block identifiers representing a loop and
      * returns a list of the same identifiers ordered such that each block
      * appears before any of its successors.
      *
      * @param loop
      *   A list of integers representing the block identifiers in the loop.
      * @return
      *   A list of integers representing the block identifiers ordered by their
      *   dependencies.
      */
    def orderLoopBlocks(loop: List[Int]): List[Int] = {
      val orderedBlocks = mutable.ListBuffer[Int]()
      val visited = mutable.Set[Int]()
      val queue = mutable.Queue[Int](loop.min)

      while (queue.nonEmpty) {
        val block = queue.dequeue()
        if (!visited.contains(block)) {
          visited.add(block)
          orderedBlocks.append(block)
          queue.enqueueAll(
            blocks(block).successors.filter(loop.contains).sorted
          )
        }
      }

      orderedBlocks.toList
    }

    /** Computes the post-dominators for each block in the control flow graph.
      *
      * @return
      *   A map where the keys are block identifiers and the values are sets of
      *   block identifiers that post-dominate the corresponding block.
      */
    def computePostDominators(): Map[Int, Set[Int]] = {
      val blockKeys: Set[Int] = blocks.keys.toSet
      val postDominators = mutable.Map[Int, Set[Int]]()

      for (b <- blockKeys) {
        postDominators(b) = blockKeys
      }

      var changed = true
      while (changed) {
        changed = false
        for (b <- blockKeys) {
          val newPostDom = (blocks(b).successors
            .map(postDominators)
            .reduceOption(_ intersect _)
            .getOrElse(blockKeys)) + b
          if (newPostDom != postDominators(b)) {
            postDominators(b) = newPostDom
            changed = true
          }
        }
      }

      postDominators.toMap
    }

    /** Computes the immediate post-dominators for each node in a control flow
      * graph.
      *
      * @param postDominators
      *   A map where the keys are node identifiers and the values are sets of
      *   node identifiers representing the post-dominators of the corresponding
      *   key node.
      * @return
      *   A map where the keys are node identifiers and the values are the
      *   immediate post-dominator of the corresponding key node.
      */
    def computeImmediatePostDominators(
        postDominators: Map[Int, Set[Int]]
    ): Map[Int, Int] = {
      val iPostDom = mutable.Map[Int, Int]()

      for ((b, postDomSet) <- postDominators) {
        val candidates = postDomSet - b
        if (candidates.nonEmpty) {
          iPostDom(b) = candidates.minBy(c => postDominators(c).size)
        }
      }

      iPostDom.toMap
    }

    /** Detects and returns a set of tuples representing if-then-else blocks in
      * the control flow graph. Each tuple contains three integers: the block ID
      * of the if block, the block ID of the then block, and the block ID of the
      * else block.
      *
      * This method computes the post-dominators and immediate post-dominators
      * of the blocks in the control flow graph to identify the merge points of
      * the if-then-else structures.
      *
      * @return
      *   A set of tuples (ifBlockId, thenBlockId, elseBlockId) representing the
      *   detected if-then-else blocks.
      */
    def detectIfThenElse(): Set[(Int, Int, Int)] = {
      val postDominators = computePostDominators()
      val immediatePostDominators = computeImmediatePostDominators(
        postDominators
      )

      val ifThenElseBlocks = mutable.Set[(Int, Int, Int)]()

      for ((blockId, block) <- blocks) {
        if (block.successors.size == 2) {
          val (thenBlock, elseBlock) =
            (block.successors.head, block.successors(1))

          val immediateMergePoint = immediatePostDominators.get(thenBlock)

          immediateMergePoint match {
            case Some(mergePoint)
                if immediatePostDominators
                  .get(elseBlock)
                  .contains(mergePoint) =>
              ifThenElseBlocks += ((blockId, thenBlock, elseBlock))
            case _ =>
          }
        }
      }

      ifThenElseBlocks.toSet
    }

  }
}
