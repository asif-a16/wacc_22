package wacc.backend

import wacc.backend.Size._
import wacc.backend.Instr._
import wacc.backend.GenericReg._

import wacc.util.min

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
  var changed = true

  def getter(reg: GenericReg): Size = reg match {
    case x: MappedGenericReg => reg.size
    case Generic(id, s)      => sizeMap.getOrElse(id, s)
    case RSPOffset()         => QWORD
  }

  def add(x: GenericReg, size: Size): Boolean = x match {
    case x: Generic if (sizeMap.getOrElse(x.id, QWORD) != size) =>
      sizeMap(x.id) = size
      true
    case _ => false
  }

  var mod: Seq[Instr[GenericReg]] = instrs

  def fizzleTwo(
      o: Instr[GenericReg],
      o1: Operand[GenericReg],
      o2: Operand[GenericReg]
  ) = (o1, o2) match {
    case (r1: GenericReg, r2: GenericReg) =>
      val newSize = min(getter(r1), getter(r2))
      changed ||= add(r1, newSize) || add(r2, newSize)
      o
    case _ => o
  }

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
      case c: Compare[GenericReg] => fizzleTwo(c, c.fst, c.snd)
      case b: BinOp[GenericReg]   => fizzleTwo(b, b.d, b.s)
      case x                      => x
    }
  }
  (mod, sizeMap.toMap)
}
