package wacc.decompiler.backend.aet

import wacc.decompiler.backend.map.Type

/** Represents a node in the Abstract Expression Tree (AET).
  */
sealed trait AETNode

/** Represents an expression node in the AET.
  */
sealed trait AETExpr extends AETNode

/** Represents an instruction node in the AET.
  */
sealed trait AETInstr extends AETNode

/** Represents a unary expression node in the AET.
  */
sealed trait UnaryAETExpr extends AETExpr {
  val expr: AETExpr
}

/** Represents a binary expression node in the AET.
  */
sealed trait BinaryAETExpr extends AETExpr {
  val lhs: AETExpr
  val rhs: AETExpr
}

object AET {

  /** Represents an immediate value in the AET.
    * @param value
    *   the immediate value
    */
  case class Imm(val value: Int) extends AETExpr

  /** Represents a variable in the AET.
    * @param id
    *   the variable identifier
    */
  case class Var(val id: String) extends AETExpr

  /** Represents a constant in the AET.
    * @param id
    *   the constant identifier
    */
  case class Const(val id: String) extends AETExpr

  /** Represents an array access expression in the AET.
    *
    * @param arr
    *   The variable representing the array being accessed.
    * @param index
    *   The expression representing the index at which the array is accessed.
    */
  case class ArrAccess(val arr: AETExpr, val index: AETExpr) extends AETExpr

  /** Represents an array in the AET.
    *
    * @param elems
    *   The elements of the array, represented as an AET expression.
    */
  case class Array(val elems: Seq[AETExpr]) extends AETExpr

  /** Represents an empty expression in the AET.
    */
  case class Empty() extends AETExpr

  /** Represents an addition operation in the AET.
    * @param lhs
    *   the left-hand side expression
    * @param rhs
    *   the right-hand side expression
    */
  case class Add(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr

  /** Represents a subtraction operation in the AET.
    * @param lhs
    *   the left-hand side expression
    * @param rhs
    *   the right-hand side expression
    */
  case class Sub(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr

  /** Represents a multiplication operation in the AET.
    * @param lhs
    *   the left-hand side expression
    * @param rhs
    *   the right-hand side expression
    */
  case class Mul(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr

  /** Represents a division operation in the AET.
    * @param lhs
    *   the left-hand side expression
    * @param rhs
    *   the right-hand side expression
    */
  case class Div(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr

  /** Represents a modulo operation in the AET.
    * @param lhs
    *   the left-hand side expression
    * @param rhs
    *   the right-hand side expression
    */
  case class Mod(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr

  /** Represents a negation operation in the AET.
    * @param expr
    *   the expression to negate
    */
  case class Neg(val expr: AETExpr) extends UnaryAETExpr

  /** Represents a logical NOT operation in the AET.
    * @param expr
    *   the expression to negate
    */
  case class Not(val expr: AETExpr) extends UnaryAETExpr

  /** Represents an equality comparison in the AET.
    * @param lhs
    *   the left-hand side expression
    * @param rhs
    *   the right-hand side expression
    */
  case class Eq(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr

  /** Represents an inequality comparison in the AET.
    * @param lhs
    *   the left-hand side expression
    * @param rhs
    *   the right-hand side expression
    */
  case class Neq(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr

  /** Represents a less-than comparison in the AET.
    * @param lhs
    *   the left-hand side expression
    * @param rhs
    *   the right-hand side expression
    */
  case class Lt(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr

  /** Represents a less-than-or-equal-to comparison in the AET.
    * @param lhs
    *   the left-hand side expression
    * @param rhs
    *   the right-hand side expression
    */
  case class Lte(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr

  /** Represents a greater-than comparison in the AET.
    * @param lhs
    *   the left-hand side expression
    * @param rhs
    *   the right-hand side expression
    */
  case class Gt(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr

  /** Represents a greater-than-or-equal-to comparison in the AET.
    * @param lhs
    *   the left-hand side expression
    * @param rhs
    *   the right-hand side expression
    */
  case class Gte(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr

  /** Represents a logical AND operation in the AET.
    * @param lhs
    *   the left-hand side expression
    * @param rhs
    *   the right-hand side expression
    */
  case class And(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr

  /** Represents a logical OR operation in the AET.
    * @param lhs
    *   the left-hand side expression
    * @param rhs
    *   the right-hand side expression
    */
  case class Or(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr

  /** Represents a logical XOR operation in the AET.
    * @param lhs
    *   the left-hand side expression
    * @param rhs
    *   the right-hand side expression
    */
  case class Xor(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr

  /** Represents an assignment instruction in the AET.
    * @param v
    *   the variable to assign to
    * @param expr
    *   the expression to assign
    */
  case class Asgn(val v: AETExpr, val expr: AETExpr) extends AETInstr

  /** Represents an if-else instruction in the AET.
    * @param cond
    *   the condition expression
    * @param ifBlock
    *   the instructions to execute if the condition is true
    * @param elseBlock
    *   the instructions to execute if the condition is false
    */
  case class IfElse(
      val cond: AETExpr,
      val ifBlock: Seq[AETInstr],
      val elseBlock: Seq[AETInstr]
  ) extends AETInstr

  /** Represents a while loop instruction in the AET.
    * @param cond
    *   the condition expression
    * @param body
    *   the instructions to execute while the condition is true
    */
  case class While(val cond: AETExpr, val body: Seq[AETInstr]) extends AETInstr

  /** Represents a function call instruction in the AET.
    * @param id
    *   the function identifier
    * @param args
    *   the arguments to pass to the function
    */
  case class Call(val id: String, val args: Seq[(String, AETExpr)]) extends AETInstr

  /** Represents a read instruction in the AET.
    * @param t
    *   the type of the variable to read into
    * @param v
    *   the variable to read into
    * @param default
    *   the default value to use if the read fails
    */
  case class Read(val t: Type, val v: Var, val default: AETExpr)
      extends AETInstr

  /** Represents a print instruction in the AET.
    * @param t
    *   the type of the expression to print
    * @param expr
    *   the expression to print
    */
  case class Print(val t: Type, val expr: AETExpr) extends AETInstr

  /** Represents a println instruction in the AET.
    */
  case class Println() extends AETInstr

  /** Represents an exit instruction in the AET.
    * @param expr
    *   the expression to evaluate for the exit code
    */
  case class Exit(val expr: AETExpr) extends AETInstr

  /**
   * Represents a return instruction in the AET.
   *
   * @param expr The expression to be returned.
   */
  case class Return(val expr: AETExpr) extends AETInstr

  def eval(expr: AETExpr): Int = {
    expr match {
      case Imm(value) => value
      case Add(lhs, rhs) => eval(lhs) + eval(rhs)
      case Sub(lhs, rhs) => eval(lhs) - eval(rhs)
      case Mul(lhs, rhs) => eval(lhs) * eval(rhs)
      case Div(lhs, rhs) => eval(lhs) / eval(rhs)
      case Mod(lhs, rhs) => eval(lhs) % eval(rhs)
      case _          => throw new IllegalArgumentException("Cannot evaluate non-immediate expression")
    }
  }
}
