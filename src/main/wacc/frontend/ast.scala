package wacc.frontend

import scala.language.implicitConversions
import wacc.frontend.parser.bridges._

object ast {
  case class Symbol(ty: Type)
  type SymbolTable = Map[String, Symbol]

  protected sealed trait ASTLeaf {
    def prettyPrint(indent: Int): String
    val pos: Pos
  } 

  protected trait SymbolTableable extends ASTLeaf {
    type StmtType <: SymbolTableable
    val stmts: List[Stmt[StmtType]]

    def prettyPrint(indent: Int): String = stmts.map(_.prettyPrint(indent)).mkString("\n")
  }

  case class Raw(val s: List[Stmt[Raw]])(override val pos: Pos) extends SymbolTableable {
    type StmtType = Raw
    val stmts = s
  }

  object Raw extends ParserBridgePos1[List[Stmt[Raw]], Raw] {
    def apply(x: List[Stmt[Raw]])(pos: Pos): Raw = new Raw(x)(pos)
    implicit def rawToList(raw: Raw): List[Stmt[Raw]] = raw.stmts
  }

  case class SymbolTabled(s: List[Stmt[SymbolTabled]], scope: SymbolTable)(override val pos: Pos) extends SymbolTableable {
    type StmtType = SymbolTabled
    val stmts = s
    
    def <+>[T <: SymbolTableable](x: Stmt[T]): SymbolTabled = SymbolTabled(x.asInstanceOf[Stmt[SymbolTabled]] :: s, scope)(x.pos)
  }

  enum Expr extends ASTLeaf {
    case Not(e: Expr)(override val pos: Pos) // !
    case Neg(e: Expr)(override val pos: Pos) // unary minus
    case Len(e: Expr)(override val pos: Pos)
    case Ord(e: Expr)(override val pos: Pos)
    case Chr(e: Expr)(override val pos: Pos)
    case Mul(x: Expr, y: Expr)(override val pos: Pos)
    case Div(x: Expr, y: Expr)(override val pos: Pos)
    case Mod(x: Expr, y: Expr)(override val pos: Pos)
    case Add(x: Expr, y: Expr)(override val pos: Pos)
    case Sub(x: Expr, y: Expr)(override val pos: Pos) // binary minus
    case Greater(x: Expr, y: Expr)(override val pos: Pos) // >
    case GreaterEq(x: Expr, y: Expr)(override val pos: Pos) // >=
    case Less(x: Expr, y: Expr)(override val pos: Pos) // <
    case LessEq(x: Expr, y: Expr)(override val pos: Pos) // <=
    case Eq(x: Expr, y: Expr)(override val pos: Pos) // ==
    case Neq(x: Expr, y: Expr)(override val pos: Pos) // !=
    case And(x: Expr, y: Expr)(override val pos: Pos) // &&
    case Or(x: Expr, y: Expr)(override val pos: Pos) // ||
    case IntLiteral(x: Int)(override val pos: Pos)
    case BoolLiteral(b: Boolean)(override val pos: Pos)
    case CharLiteral(c: Char)(override val pos: Pos)
    case StrLiteral(v: String)(override val pos: Pos)
    case Identifier(ident: String)(override val pos: Pos)
    case PairLiteral(override val pos: Pos) // null
    case ArrayElem(i: String, es: List[Expr])(override val pos: Pos)
    case Fst(e: Expr)(override val pos: Pos)
    case Snd(e: Expr)(override val pos: Pos)
    case ArrayLiter(es: List[Expr])(override val pos: Pos)
    case NewPair(fst: Expr, snd: Expr)(override val pos: Pos)
    case Call(ident: String, args: List[Expr])(override val pos: Pos)

    def prettyPrint(indent: Int): String = ("\t" * indent) + (this match {
      case Not(e) => s"!(${e.prettyPrint})"
      case Neg(e) => s"-(${e.prettyPrint})"
      case Len(e) => s"len ${e.prettyPrint}"
      case Ord(e) => s"ord ${e.prettyPrint}"
      case Chr(e) => s"chr ${e.prettyPrint}"
      case Mul(x, y) => s"(${x.prettyPrint} * ${y.prettyPrint})"
      case Div(x, y) => s"(${x.prettyPrint} / ${y.prettyPrint})"
      case Mod(x, y) => s"(${x.prettyPrint} % ${y.prettyPrint})"
      case Add(x, y) => s"(${x.prettyPrint} + ${y.prettyPrint})"
      case Sub(x, y) => s"(${x.prettyPrint} - ${y.prettyPrint})"
      case Greater(x, y) => s"(${x.prettyPrint} > ${y.prettyPrint})"
      case GreaterEq(x, y) => s"(${x.prettyPrint} >= ${y.prettyPrint})"
      case Less(x, y) => s"(${x.prettyPrint} < ${y.prettyPrint})"
      case LessEq(x, y) => s"(${x.prettyPrint} <= ${y.prettyPrint})"
      case Eq(x, y) => s"(${x.prettyPrint} == ${y.prettyPrint})"
      case Neq(x, y) => s"(${x.prettyPrint} != ${y.prettyPrint})"
      case And(x, y) => s"(${x.prettyPrint} && ${y.prettyPrint})"
      case Or(x, y) => s"(${x.prettyPrint} || ${y.prettyPrint})"
      case IntLiteral(x) => x.toString
      case BoolLiteral(b) => b.toString
      case CharLiteral(c) => s"'$c'"
      case StrLiteral(v) => s""""$v""""
      case Identifier(ident) => ident
      case PairLiteral(_) => "null"
      case ArrayElem(i, es) => s"$i[${es.map(_.prettyPrint).mkString(", ")}]"
      case Fst(e) => s"fst ${e.prettyPrint}"
      case Snd(e) => s"snd ${e.prettyPrint}"
      case ArrayLiter(es) => s"[${es.map(_.prettyPrint).mkString(", ")}]"
      case NewPair(fst, snd) => s"newpair (${fst.prettyPrint}, ${snd.prettyPrint})"
      case Call(ident, args) => s"call $ident(${args.map(_.prettyPrint).mkString(", ")})"
    })
  }

  sealed trait Binop

  object Expr {
    object Not extends ParserBridgePos1[Expr, Expr]
    object Neg extends ParserBridgePos1[Expr, Expr]
    object Len extends ParserBridgePos1[Expr, Expr]
    object Ord extends ParserBridgePos1[Expr, Expr]
    object Chr extends ParserBridgePos1[Expr, Expr]
    object Mul extends ParserBridgePos2[Expr, Expr, Expr]
    object Div extends ParserBridgePos2[Expr, Expr, Expr]
    object Mod extends ParserBridgePos2[Expr, Expr, Expr]
    object Add extends ParserBridgePos2[Expr, Expr, Expr]
    object Sub extends ParserBridgePos2[Expr, Expr, Expr]
    object Greater extends ParserBridgePos2[Expr, Expr, Expr]
    object GreaterEq extends ParserBridgePos2[Expr, Expr, Expr]
    object Less extends ParserBridgePos2[Expr, Expr, Expr]
    object LessEq extends ParserBridgePos2[Expr, Expr, Expr]
    object Eq extends ParserBridgePos2[Expr, Expr, Expr]
    object Neq extends ParserBridgePos2[Expr, Expr, Expr]
    object And extends ParserBridgePos2[Expr, Expr, Expr]
    object Or extends ParserBridgePos2[Expr, Expr, Expr]
    object IntLiteral extends ParserBridgePos1[Int, Expr]
    object BoolLiteral extends ParserBridgePos1[Boolean, Expr]
    object CharLiteral extends ParserBridgePos1[Char, Expr]
    object StrLiteral extends ParserBridgePos1[String, Expr]
    object Identifier extends ParserBridgePos1[String, Expr]
    object ArrayElem extends ParserBridgePos2[String, List[Expr], Expr]
    object Fst extends ParserBridgePos1[Expr, Expr]
    object Snd extends ParserBridgePos1[Expr, Expr]
    object ArrayLiter extends ParserBridgePos1[List[Expr], Expr]
    object NewPair extends ParserBridgePos2[Expr, Expr, Expr]
    object Call extends ParserBridgePos2[String, List[Expr], Expr]
  }

  enum Type extends ASTLeaf {
    case TInt(override val pos: Pos)
    case TBool(override val pos: Pos)
    case TChar(override val pos: Pos)
    case TString(override val pos: Pos)
    case TArray(t: Type)(override val pos: Pos)
    case TPair(fst: Type, snd: Type)(override val pos: Pos)
    case TErasedPair(override val pos: Pos)

    def prettyPrint(ident: Int): String = ("\n" * ident) + (this match {
      case TInt(_) => "int"
      case TBool(_) => "bool"
      case TChar(_) => "char"
      case TString(_) => "string"
      case TArray(t) => s"${t.prettyPrint}[]"
      case TPair(fst, snd) => s"pair(${fst.prettyPrint}, ${snd.prettyPrint})"
      case TErasedPair(_) => "pair"
    })
  }

  object Type { 
    object TInt extends ParserBridgePos0[Type]
    object TBool extends ParserBridgePos0[Type]
    object TChar extends ParserBridgePos0[Type]
    object TString extends ParserBridgePos0[Type]
    object TArray extends ParserBridgePos1[Type, Type]
    object TPair extends ParserBridgePos2[Type, Type, Type]
    object TErasedPair extends ParserBridgePos0[Type]
  }

  case class Program[T <: SymbolTableable](funcs: List[Func[T]], stmts: T)(override val pos: Pos) extends ASTLeaf {
    def prettyPrint(ident: Int): String = ???
  }

  object Program extends ParserBridgePos2[List[Func[Raw]], Raw, Program[Raw]] {
    def apply(x1: List[Func[Raw]], x2: Raw)(pos: Pos): Program[Raw] = Program[Raw](x1, x2)(pos)
  }

  case class Func[T <: SymbolTableable](
      t: Type,
      ident: String,
      params: List[Param],
      stmts: T
  )(override val pos: Pos) extends ASTLeaf {
    def prettyPrint(indent: Int): String = ???
  }
  object Func extends ParserBridgePos4[Type, String, List[Param], Raw, Func[Raw]] {
    def apply(x1: Type, x2: String, x3: List[Param], x4: Raw)(pos: Pos): Func[Raw] = Func[Raw](x1, x2, x3, x4)(pos)
  }

  case class Param(t: Type, ident: String)(override val pos: Pos) extends ASTLeaf {
    def prettyPrint(indent: Int): String = s"${t.prettyPrint} $ident"
  }
  object Param extends ParserBridgePos2[Type, String, Param]

  enum Stmt[+T <: SymbolTableable] extends ASTLeaf {
    case Skip(override val pos: Pos) extends Stmt[Nothing]
    case Declare(t: Type, ident: String, rvalue: Expr)(override val pos: Pos) extends Stmt[Nothing]
    case Asgn(l: Expr, r: Expr)(override val pos: Pos) extends Stmt[Nothing]
    case Read(l: Expr)(override val pos: Pos) extends Stmt[Nothing]
    case Free(e: Expr)(override val pos: Pos) extends Stmt[Nothing]
    case Return(e: Expr)(override val pos: Pos) extends Stmt[Nothing]
    case Exit(e: Expr)(override val pos: Pos) extends Stmt[Nothing]
    case Print(e: Expr)(override val pos: Pos) extends Stmt[Nothing]
    case Println(e: Expr)(override val pos: Pos) extends Stmt[Nothing]
    case If(e: Expr, stmt1: T, stmt2: T)(override val pos: Pos) extends Stmt[T]
    case While(e: Expr, stmt: T)(override val pos: Pos) extends Stmt[T]
    case Begin(stmt: T)(override val pos: Pos) extends Stmt[T]

    def prettyPrint(indent: Int): String = ("\t" * indent) + (this match {
      case Skip(_) => "skip"
      case Declare(t, ident, rvalue) => s"${t.prettyPrint} $ident = ${rvalue.prettyPrint}"
      case Asgn(l, r) => s"${l.prettyPrint} = ${r.prettyPrint}"
      case Read(l) => s"read ${l.prettyPrint}"
      case Free(e) => s"free ${e.prettyPrint}"
      case Return(e) => s"return ${e.prettyPrint}"
      case Exit(e) => s"exit ${e.prettyPrint}"
      case Print(e) => s"print ${e.prettyPrint}"
      case Println(e) => s"println ${e.prettyPrint}"
      case If(e, stmt1, stmt2) => s"if ${e.prettyPrint} then ${stmt1.prettyPrint(indent + 1)} else ${stmt2.prettyPrint(indent + 1)} fi"
      case While(e, stmt) => s"while ${e.prettyPrint} do ${stmt.prettyPrint(indent + 1)} done"
      case Begin(stmt) => s"begin ${stmt.prettyPrint(indent + 1)} end"
    })
  }

  object Stmt {
    object Skip extends ParserBridgePos0[Stmt[Raw]]
    object Declare extends ParserBridgePos3[Type, String, Expr, Stmt[Raw]]
    object Asgn extends ParserBridgePos2[Expr, Expr, Stmt[Raw]]
    object Read extends ParserBridgePos1[Expr, Stmt[Raw]]
    object Free extends ParserBridgePos1[Expr, Stmt[Raw]]
    object Return extends ParserBridgePos1[Expr, Stmt[Raw]]
    object Exit extends ParserBridgePos1[Expr, Stmt[Raw]]
    object Print extends ParserBridgePos1[Expr, Stmt[Raw]]
    object Println extends ParserBridgePos1[Expr, Stmt[Raw]]

    object If extends ParserBridgePos3[Expr, Raw, Raw, Stmt[Raw]] {
      def apply(cond: Expr, thenBranch: Raw, elseBranch: Raw)(pos: Pos): Stmt[Raw] =
        If[Raw](cond, thenBranch, elseBranch)(pos)
    }

    object While extends ParserBridgePos2[Expr, Raw, Stmt[Raw]] {
      def apply(cond: Expr, body: Raw)(pos: Pos): Stmt[Raw] =
        While[Raw](cond, body)(pos)
    }

    object Begin extends ParserBridgePos1[Raw, Stmt[Raw]] {
      def apply(body: Raw)(pos: Pos): Stmt[Raw] =
        Begin[Raw](body)(pos)
    }
  }

  type ParseTree = Program[Raw]
  type AST = Program[SymbolTabled]
}
