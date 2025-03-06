package wacc.backend

/**
 * A sealed trait representing a directive in the backend instruction set.
 * 
 * @tparam T A type parameter that must be a subtype of `Reg[T]`.
 * 
 * This trait extends the `Instr[T]` trait and creates the `toAsm` method
 * to convert the directive to its assembly representation.
 */
sealed trait Directive[T <: Reg[T]] extends Instr[T] {
  def asAsm: String
}

object Directive {

  /** Represents an Intel syntax directive in assembly language.
    *
    * @param additional
    *   Additional options or parameters for the Intel syntax directive.
    */
  case class IntelSyntax[T <: Reg[T]](additional: String) extends Directive[T] {
    override def asAsm: String = s".intel_syntax $additional"
  }

  /** Represents a section directive.
    * @param section
    *   The section name.
    */
  case class Section[T <: Reg[T]](section: String) extends Directive[T] {
    override def asAsm: String = s".section $section"
  }

  /** Represents a global directive.
    * @param symbol
    *   The symbol name.
    */
  case class Global[T <: Reg[T]](symbol: String) extends Directive[T] {
    override def asAsm: String = s".globl $symbol"
  }

  /** Represents an extern directive.
    * @param symbol
    *   The symbol name.
    */
  case class Extern[T <: Reg[T]](symbol: String) extends Directive[T] {
    override def asAsm: String = s".extern $symbol"
  }

  /** Represents an align directive.
    * @param alignment
    *   The alignment value.
    */
  case class Align[T <: Reg[T]](alignment: Int) extends Directive[T] {
    override def asAsm: String = s"  .align $alignment"
  }

  /** Represents a byte directive.
    * @param value
    *   The byte value.
    */
  case class Byte[T <: Reg[T]](value: Int) extends Directive[T] {
    override def asAsm: String = s"  .byte $value"
  }

  /** Represents a int directive.
    * @param value
    *   The int value.
    */
  case class IntDir[T <: Reg[T]](value: Int) extends Directive[T] {
    override def asAsm: String = s"  .int $value"
  }

  /** Represents an ascii directive.
    * @param str
    *   The ASCII string.
    */
  case class Ascii[T <: Reg[T]](str: String) extends Directive[T] {
    override def asAsm: String =
      s"  .ascii \"${str.replace("\"", "\\\"").replace("\n", "\\n").replace("\r", "\\r")}\""
  }

  /** Represents an asciz directive.
    * @param str
    *   The null-terminated ASCII string.
    */
  case class Asciz[T <: Reg[T]](str: String) extends Directive[T] {
    override def asAsm: String =
      s"  .asciz \"${str.replace("\"", "\\\"").replace("\n", "\\n").replace("\r", "\\r")}\""
  }

  /** Represents a `.text` directive in assembly language. This class extends
    * the `Directive` class and overrides the `toAsm` method to return the
    * string representation of the `.text` directive.
    */
  case class Text[T <: Reg[T]]() extends Directive[T] {
    override def asAsm: String = s".text"
  }
}
