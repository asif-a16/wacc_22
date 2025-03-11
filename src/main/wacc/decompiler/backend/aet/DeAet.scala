package wacc.decompiler.backend.aet

sealed trait AETNode

sealed trait AETExpr extends AETNode

sealed trait AETInstr extends AETNode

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
  case class Const(val id: String) extends AETExpr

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

  case class Asgn(val v: Var, val expr: AETExpr) extends AETInstr
  case class IfElse(
      val cond: AETExpr,
      val ifBlock: Seq[AETInstr],
      val elseBlock: Seq[AETInstr]
  ) extends AETInstr
  case class While(val cond: AETExpr, val body: Seq[AETInstr]) extends AETInstr
  case class Call(val id: String, val args: Seq[AETExpr]) extends AETInstr
  case class Read(val v: Var) extends AETInstr
  case class Print(val expr: AETExpr) extends AETInstr
  case class Println() extends AETInstr
  case class Exit(val expr: AETExpr) extends AETInstr
}
