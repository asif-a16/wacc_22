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

    def constructSimplifiedCFG(
        isJump: T => Boolean
    ): ControlFlowGraph[T] = {
      val jumpGroups = mutable.Map[Int, mutable.ListBuffer[Int]]()

      // Step 1: Group blocks that *only* jump to the same target
      for ((blockId, block) <- blocks) {
        if (block.instructions.nonEmpty && block.successors.size == 1) {
          val onlyJumps = block.instructions.forall(isJump)
          if (onlyJumps) {
            val target = block.successors.head
            val group = jumpGroups.getOrElseUpdate(target, mutable.ListBuffer())
            group += blockId
          }
        }
      }

      // Step 2: Create merged block map
      val idMapping = mutable.Map[Int, Int]() // oldBlockId -> newBlockId
      val mergedBlocks = mutable.Map[Int, BasicBlock[T]]()

      for ((target, group) <- jumpGroups) {
        val mergedId = group.min
        val mergedInstructions =
          group.flatMap(id => blocks(id).instructions).toList
        val allPredecessors = group
          .flatMap(id => blocks(id).predecessors)
          .filterNot(group.contains)
          .distinct

        mergedBlocks(mergedId) = BasicBlock(
          id = mergedId,
          instructions = mergedInstructions,
          successors = List(target),
          predecessors = allPredecessors.result()
        )

        group.foreach(id => idMapping(id) = mergedId)
      }

      // Step 3: Add remaining blocks (not merged)
      for ((id, block) <- blocks if !idMapping.contains(id)) {
        mergedBlocks(id) = block.copy() // copy to detach from old graph
      }

      // Step 4: Rewrite successors and predecessors with updated IDs
      val newBlocks = mergedBlocks.map { case (id, block) =>
        val newSuccessors =
          block.successors.map(s => idMapping.getOrElse(s, s)).distinct
        val newPredecessors =
          block.predecessors.map(p => idMapping.getOrElse(p, p)).distinct
        id -> block.copy(
          successors = newSuccessors,
          predecessors = newPredecessors
        )
      }

      ControlFlowGraph(newBlocks.toMap)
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
      *   A set of pairs: (conditionBlockId, loopBody), where loopBody is the
      *   list of blocks in the loop excluding the condition block.
      */
    def findLoops(
        dominators: Map[Int, Set[Int]],
        isCall: T => Boolean
    ): Set[(Int, Seq[Int])] = {
      var loops = Set[(Int, List[Int])]()

      for ((blockId, block) <- blocks) {
        for (succ <- block.successors) {
          val lastInstr = block.instructions.lastOption
          lastInstr match {
            case Some(instr) if isCall(instr) =>
            // Ignore back edges if it's a call
            case _ =>
              if (dominators(blockId).contains(succ)) {
                // Back edge found: blockId -> succ (succ dominates blockId)
                val loopHeader = succ
                val loopBody = mutable.ListBuffer[Int]()

                val queue = mutable.Queue[Int](blockId)
                while (queue.nonEmpty) {
                  val current = queue.dequeue()
                  if (!loopBody.contains(current) && current != loopHeader) {
                    loopBody.addOne(current)
                    queue.enqueueAll(
                      blocks(current).predecessors.filterNot(loopBody.contains)
                    )
                  }
                }

                // Ensure all loop body blocks are dominated by the header
                if (loopBody.forall(b => dominators(b).contains(loopHeader))) {
                  loops += ((loopHeader, loopBody.toList.sorted))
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

    def detectIfThenElse(): Set[(Int, Seq[Int], Seq[Int])] = {
      val postDominators = computePostDominators()
      val immediatePostDominators = computeImmediatePostDominators(
        postDominators
      )

      val ifThenElseBlocks = mutable.Set[(Int, Seq[Int], Seq[Int])]()

      // Helper to collect all blocks in a branch up to (but not including) the merge point
      def collectBranchBlocks(start: Int, stop: Int): Set[Int] = {
        val visited = mutable.Set[Int]()
        val worklist = mutable.Stack(start)

        while (worklist.nonEmpty) {
          val current = worklist.pop()
          if (current != stop && !visited.contains(current)) {
            visited += current
            worklist.pushAll(
              blocks(current).successors.filterNot(visited.contains)
            )
          }
        }

        visited.toSet
      }

      for ((blockId, block) <- blocks) {
        if (block.successors.size == 2) {
          val thenBlock = block.successors.head
          val elseBlock = block.successors(1)

          val maybeMerge = immediatePostDominators.get(thenBlock)
          maybeMerge match {
            case Some(mergePoint)
                if immediatePostDominators
                  .get(elseBlock)
                  .contains(mergePoint) =>
              val thenBlocksRaw = collectBranchBlocks(thenBlock, mergePoint)
              val elseBlocksRaw = collectBranchBlocks(elseBlock, mergePoint)

              val common = thenBlocksRaw intersect elseBlocksRaw

              val thenBlocks = (thenBlocksRaw -- common).toSeq.sorted
              val elseBlocks = (elseBlocksRaw -- common).toSeq.sorted

              if (thenBlocks.nonEmpty && elseBlocks.nonEmpty)
                ifThenElseBlocks += ((blockId, thenBlocks, elseBlocks))
            case _ =>
          }
        }
      }

      ifThenElseBlocks.toSet
    }
  }
}
