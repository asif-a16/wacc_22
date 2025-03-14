package wacc.decompiler.backend.map

sealed trait WaccNode

private val tab = "    "

sealed trait WaccExpr extends WaccNode {
  import Wacc._

  def name(): String = this match {
    case WEmpty()     => "???"
    case WInt(value)  => value.toString
    case WBool(value) => value.toString
    case WChar(value) => s"'$value'"
    case WString(value) =>
      "\"" + value.flatMap {
        case '\n' => "\\n"
        case '\r' => "\\r"
        case '\t' => "\\t"
        case '\\' => "\\\\"
        case '\b' => "\\b"
        case '"'  => "\\\""
        case '\'' => "\\'"
        case c    => c.toString
      } + "\""
    case WVar(id) => id
    case WNull()  => "null"

    case WPair(fst, snd) => s"(${fst.name()}, ${snd.name()})"
    case WArray(elems)   => elems.map(_.name()).mkString("[", ", ", "]")
    case WArrAccess(arr, index) =>
      s"${arr.name()}[${index.name()}]"
    case WPairAccess(pair, fst) =>
      s"${pair.name()}${if (fst) ".fst" else ".snd"}"

    case WAdd(lhs, rhs) => s"(${lhs.name()}) + (${rhs.name()})"
    case WSub(lhs, rhs) => s"(${lhs.name()}) - (${rhs.name()})"
    case WMul(lhs, rhs) => s"(${lhs.name()}) * (${rhs.name()})"
    case WDiv(lhs, rhs) => s"(${lhs.name()}) / (${rhs.name()})"
    case WMod(lhs, rhs) => s"(${lhs.name()}) % (${rhs.name()})"
    case WNeg(expr)     => s"-(${expr.name()})"

    case WEq(lhs, rhs)  => s"(${lhs.name()}) == (${rhs.name()})"
    case WNeq(lhs, rhs) => s"(${lhs.name()}) != (${rhs.name()})"
    case WLt(lhs, rhs)  => s"(${lhs.name()}) < (${rhs.name()})"
    case WLte(lhs, rhs) => s"(${lhs.name()}) <= (${rhs.name()})"
    case WGt(lhs, rhs)  => s"(${lhs.name()}) > (${rhs.name()})"
    case WGte(lhs, rhs) => s"(${lhs.name()}) >= (${rhs.name()})"
    case WAnd(lhs, rhs) => s"(${lhs.name()}) && (${rhs.name()})"
    case WOr(lhs, rhs)  => s"(${lhs.name()}) || (${rhs.name()})"
    case WNot(expr)     => s"!(${expr.name()})"

    case WLen(expr) => s"len (${expr.name()})"
    case WOrd(expr) => s"ord (${expr.name()})"
    case WChr(expr) => s"chr (${expr.name()})"

    case WCall(id, args) =>
      s"call $id(${args.map(_._3.name()).mkString(", ")})"
  }
}

sealed trait WaccStmt extends WaccNode {
  import Wacc._

  def print(indent: Int): String = (tab * indent) + (this match {
    case WDeclare(t, id, expr) => s"${t.name} ${id.name()} = ${expr.name()}"
    case WAsgn(id, expr)       => s"${id.name()} = ${expr.name()}"
    case WRead(_, id, _)       => s"read ${id.name()}"
    case WPrint(_, expr)       => s"print ${expr.name()}"
    case WPrintln(_, expr)     => s"println ${expr.name()}"
    case WReturn(expr)         => s"return ${expr.name()}"
    case WExit(expr)           => s"exit ${expr.name()}"
    case Wacc.WIfElse(cond, ifBlock, elseBlock) =>
      s"if ${cond.name()} then\n" +
        prettyStmts(ifBlock, indent) +
        tab * indent + "else\n" +
        prettyStmts(elseBlock, indent) +
        tab * indent + "fi"
    case WWhile(cond, body) =>
      s"while ${cond.name()} do\n" +
        prettyStmts(body, indent) +
        tab * indent + "done"
    case WBegin(stmts) =>
      s"begin\n" +
        prettyStmts(stmts, indent) +
        tab * indent + "end"
    case WFree(expr) => s"free ${expr.name()}"
    case WSkip()     => "skip"
  })
}

sealed trait WaccBinOp(
    val lhs: WaccExpr,
    val rhs: WaccExpr,
    val innerType: Type
) extends WaccExpr

sealed trait WaccUnOp(val expr: WaccExpr, val innerType: Type) extends WaccExpr

object Wacc {
  case class WEmpty() extends WaccExpr
  case class WInt(val value: Int) extends WaccExpr
  case class WBool(val value: Boolean) extends WaccExpr
  case class WChar(val value: Char) extends WaccExpr
  case class WString(val value: String) extends WaccExpr

  case class WVar(val id: String) extends WaccExpr {
    override def equals(obj: Any): Boolean = obj match {
      case WVar(otherId) => id == otherId
      case _             => false
    }
  }

  case class WNull() extends WaccExpr

  case class WPair(val fst: WaccExpr, val snd: WaccExpr) extends WaccExpr
  case class WArray(val elems: Seq[WaccExpr]) extends WaccExpr
  case class WArrAccess(val arr: WaccExpr, val index: WaccExpr) extends WaccExpr
  case class WPairAccess(val pair: WaccExpr, val fst: Boolean) extends WaccExpr

  case class WAdd(l: WaccExpr, s: WaccExpr) extends WaccBinOp(l, s, Type.TInt)
  case class WSub(l: WaccExpr, s: WaccExpr) extends WaccBinOp(l, s, Type.TInt)
  case class WMul(l: WaccExpr, s: WaccExpr) extends WaccBinOp(l, s, Type.TInt)
  case class WDiv(l: WaccExpr, s: WaccExpr) extends WaccBinOp(l, s, Type.TInt)
  case class WMod(l: WaccExpr, s: WaccExpr) extends WaccBinOp(l, s, Type.TInt)
  case class WNeg(e: WaccExpr) extends WaccUnOp(e, Type.TInt)

  case class WEq(l: WaccExpr, r: WaccExpr) extends WaccBinOp(l, r, Type.TNone)
  case class WNeq(l: WaccExpr, r: WaccExpr) extends WaccBinOp(l, r, Type.TNone)
  case class WLt(l: WaccExpr, r: WaccExpr) extends WaccBinOp(l, r, Type.TInt)
  case class WLte(l: WaccExpr, r: WaccExpr) extends WaccBinOp(l, r, Type.TInt)
  case class WGt(l: WaccExpr, r: WaccExpr) extends WaccBinOp(l, r, Type.TInt)
  case class WGte(l: WaccExpr, r: WaccExpr) extends WaccBinOp(l, r, Type.TInt)
  case class WAnd(l: WaccExpr, r: WaccExpr) extends WaccBinOp(l, r, Type.TBool)
  case class WOr(l: WaccExpr, r: WaccExpr) extends WaccBinOp(l, r, Type.TBool)
  case class WNot(e: WaccExpr) extends WaccUnOp(e, Type.TBool)

  case class WLen(e: WaccExpr) extends WaccUnOp(e, Type.TArray(Type.TNone))
  case class WOrd(e: WaccExpr) extends WaccUnOp(e, Type.TChar)
  case class WChr(e: WaccExpr) extends WaccUnOp(e, Type.TInt)

  case class WCall(val id: String, val args: Seq[(String, Type, WaccExpr)])
      extends WaccExpr

  case class WDeclare(val t: Type, val id: WaccExpr, val expr: WaccExpr)
      extends WaccStmt
  case class WAsgn(val id: WaccExpr, val expr: WaccExpr) extends WaccStmt
  case class WRead(val t: Type, val id: WaccExpr, val default: WaccExpr)
      extends WaccStmt
  case class WPrint(val t: Type, val expr: WaccExpr) extends WaccStmt
  case class WPrintln(val t: Type, val expr: WaccExpr) extends WaccStmt
  case class WReturn(val expr: WaccExpr) extends WaccStmt
  case class WExit(val expr: WaccExpr) extends WaccStmt
  case class WIfElse(
      val cond: WaccExpr,
      val ifBlock: Seq[WaccStmt],
      val elseBlock: Seq[WaccStmt]
  ) extends WaccStmt
  case class WWhile(val cond: WaccExpr, val body: Seq[WaccStmt])
      extends WaccStmt
  case class WBegin(val stmts: Seq[WaccStmt]) extends WaccStmt
  case class WFree(val expr: WaccExpr) extends WaccStmt
  case class WSkip() extends WaccStmt

  case class WFunc(
      val t: Type,
      val id: String,
      val params: Seq[(Type, WaccExpr)],
      val stmts: Seq[WaccStmt]
  ) extends WaccNode
}

enum Type {
  case TInt
  case TBool
  case TChar
  case TString
  case TArray(val elem: Type)
  case TPair(val fst: Type, val snd: Type)
  case TNone
  case TMalleable

  def isSome: Boolean = this != TNone && this != TMalleable

  def name: String = this match {
    case TInt            => "int"
    case TBool           => "bool"
    case TChar           => "char"
    case TString         => "string"
    case TArray(elem)    => s"${elem.name}[]"
    case TPair(fst, snd) => s"(${fst.name}, ${snd.name})"
    case TNone           => "unknown"
    case TMalleable      => "any"
  }

  def <*>(other: Type): Type = this match {
    case TInt =>
      other match {
        case TInt => TInt
        case _    => TNone
      }
    case TBool =>
      other match {
        case TBool => TBool
        case _     => TNone
      }
    case TChar =>
      other match {
        case TChar => TChar
        case _     => TNone
      }
    case TString =>
      other match {
        case TString => TString
        case _       => TNone
      }
    case TArray(elem) =>
      other match {
        case TArray(otherElem) => TArray(elem <*> otherElem)
        case _                 => TNone
      }
    case TPair(fst, snd) =>
      other match {
        case TPair(otherFst, otherSnd) =>
          TPair(fst <*> otherFst, snd <*> otherSnd)
        case _ => TNone
      }
    case TMalleable => other
    case TNone      => other
  }
}

def prettyStmts(stmts: Seq[WaccStmt], indent: Int): String =
  stmts.map(_.print(indent + 1)).mkString(";\n") + "\n"

def prettyPrint(funcs: Seq[Wacc.WFunc], main: Seq[WaccStmt]): String = {
  val sb = new StringBuilder()
  sb.append("begin\n")
  for (f <- funcs) {
    sb.append(s"$tab${f.t.name} ${f.id}(")
    sb.append(f.params.map(p => s"${p._1.name} ${p._2.name()}").mkString(", "))
    sb.append(") is\n")
    sb.append(prettyStmts(f.stmts, 1))
    sb.append(s"\n${tab}end\n\n")
  }
  sb.append(prettyStmts(main, 0))
  sb.append("\nend\n")
  sb.toString()
}
