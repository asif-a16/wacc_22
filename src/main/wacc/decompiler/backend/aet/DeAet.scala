package wacc.decompiler.backend.aet

sealed trait AETNode

sealed trait AETExpr extends AETNode

sealed trait UnaryAETExpr extends AETExpr {
  val expr: AETExpr
}

sealed trait BinaryAETExpr extends AETExpr {
  val lhs: AETExpr
  val rhs: AETExpr
}

object AET {
  case class Imm(val value: Int) extends AETExpr
  case class Var(val id: String) extends AETExpr

  case class Add(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr
  case class Sub(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr
  case class Mul(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr
  case class Div(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr
  case class Mod(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr
  case class Neg(val expr: AETExpr) extends UnaryAETExpr
  case class Not(val expr: AETExpr) extends UnaryAETExpr

  case class Eq(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr
  case class Neq(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr
  case class Lt(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr
  case class Lte(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr
  case class Gt(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr
  case class Gte(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr
  case class And(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr
  case class Or(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr
  case class Xor(val lhs: AETExpr, val rhs: AETExpr) extends BinaryAETExpr

  case class Asgn(val v: Var, val expr: AETExpr) extends AETNode
  case class Label(val id: String) extends AETNode
  case class Jump(val id: String, val cond: AETExpr) extends AETNode
  case class IfElse(val cond: Seq[AETNode], val ifBlock: Seq[AETNode], val elseBlock: Seq[AETNode]) extends AETNode
  case class While(val cond: Seq[AETNode], val body: Seq[AETNode]) extends AETNode
  case class Call(val id: String, val args: Seq[AETExpr]) extends AETNode
}