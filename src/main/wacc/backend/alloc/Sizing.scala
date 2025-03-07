package wacc.backend

import wacc.backend.Instr._
import wacc.backend.GenericReg._

import scala.collection.mutable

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

  val mod = instrs.map {
    case Mov(dst, src: GenericReg, size) =>
      val actualSize = size.getOrElse(src.size)
      src match {
        case Generic(id, _) => 
          sizeMap(id) = actualSize
          Mov(dst, src.forceSize(actualSize), Some(actualSize))
        case _ => 
          Mov(dst, src, Some(actualSize))
      }
    case x => x
  }

  (mod, sizeMap.toMap)
}