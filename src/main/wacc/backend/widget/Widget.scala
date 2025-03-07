package wacc.backend.widget

import wacc.backend.Instr
import wacc.backend.RealReg

/** Represents a widget in the backend.
  */
trait Widget {

  /** The name of the widget.
    */
  val name: String

  /** Generates a sequence of instructions for the widget.
    *
    * @return
    *   A sequence of instructions.
    */
  def generate(): Seq[Instr[RealReg]]

  /** The dependencies of the widget.
    */
  val dependencies: Seq[Widget] = Nil

  /** A flag indicating whether the widget has side effects.
    *
    * @return
    *   `true` if the widget has side effects, `false` otherwise.
    */
  val sideEffects: Boolean = false

  /** Determines if there are any side effects.
    *
    * This method checks if any of the dependencies have side effects or if the
    * current instance itself has side effects.
    *
    * @return
    *   true if there are side effects, false otherwise
    */
  def getSideEffects(): Boolean =
    dependencies.exists(_.getSideEffects()) || sideEffects
}
