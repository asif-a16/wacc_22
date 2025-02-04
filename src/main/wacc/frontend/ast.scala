package wacc.frontend

import parsley.generic._
import scala.language.implicitConversions
import parsley.Parsley
import parsley.position.pos
import parsley.quick.lift2

type Pos = (Int, Int)

object ast {
  case class Symbol(ty: Type)
  type Scope = Map[String, Symbol]

  protected sealed trait ASTLeaf {
    def prettyPrint(indent: Int): String
  }

  protected trait Scopeable extends ASTLeaf {
    type StmtType <: Scopeable
    val stmts: List[Stmt[StmtType]]

    def prettyPrint(indent: Int): String =
      stmts.map(_.prettyPrint(indent)).mkString("\n")
  }

  case class Raw(val s: List[Stmt[Raw]]) extends Scopeable {
    type StmtType = Raw
    val stmts = s
  }

  object Raw extends ParserBridge1[List[Stmt[Raw]], Raw] {
    def apply(x: List[Stmt[Raw]]): Raw = new Raw(x)
    implicit def rawToList(raw: Raw): List[Stmt[Raw]] = raw.stmts
  }

  case class Scoped(s: List[Stmt[Scoped]], scope: Scope) extends Scopeable {
    type StmtType = Scoped
    val stmts = s
  }

  enum Expr extends ASTLeaf {
    case Not(e: Expr)(pos: Pos) // !
    case Neg(e: Expr)(pos: Pos) // unary minus
    case Len(e: Expr)(pos: Pos)
    case Ord(e: Expr)(pos: Pos)
    case Chr(e: Expr)(pos: Pos)
    case Mul(x: Expr, y: Expr)(pos: Pos)
    case Div(x: Expr, y: Expr)(pos: Pos)
    case Mod(x: Expr, y: Expr)(pos: Pos)
    case Add(x: Expr, y: Expr)(pos: Pos)
    case Sub(x: Expr, y: Expr)(pos: Pos) // binary minus
    case Greater(x: Expr, y: Expr)(pos: Pos) // >
    case GreaterEq(x: Expr, y: Expr)(pos: Pos) // >=
    case Less(x: Expr, y: Expr)(pos: Pos) // <
    case LessEq(x: Expr, y: Expr)(pos: Pos) // <=
    case Eq(x: Expr, y: Expr)(pos: Pos) // ==
    case Neq(x: Expr, y: Expr)(pos: Pos) // !=
    case And(x: Expr, y: Expr)(pos: Pos) // &&
    case Or(x: Expr, y: Expr)(pos: Pos) // ||
    case IntLiteral(x: Int)(pos: Pos)
    case BoolLiteral(b: Boolean)(pos: Pos)
    case CharLiteral(c: Char)(pos: Pos)
    case StrLiteral(v: String)(pos: Pos)
    case Identifier(ident: String)(pos: Pos)
    case PairLiteral // null
    case ArrayElem(i: String, es: List[Expr])(pos: Pos)
    case Fst(e: Expr)(pos: Pos)
    case Snd(e: Expr)(pos: Pos)
    case ArrayLiter(es: List[Expr])(pos: Pos)
    case NewPair(fst: Expr, snd: Expr)(pos: Pos)
    case Call(ident: String, args: List[Expr])(pos: Pos)

    def prettyPrint(indent: Int): String = ("\t" * indent) + (this match {
      case Not(e)            => s"!(${e.prettyPrint})"
      case Neg(e)            => s"-(${e.prettyPrint})"
      case Len(e)            => s"len ${e.prettyPrint}"
      case Ord(e)            => s"ord ${e.prettyPrint}"
      case Chr(e)            => s"chr ${e.prettyPrint}"
      case Mul(x, y)         => s"(${x.prettyPrint} * ${y.prettyPrint})"
      case Div(x, y)         => s"(${x.prettyPrint} / ${y.prettyPrint})"
      case Mod(x, y)         => s"(${x.prettyPrint} % ${y.prettyPrint})"
      case Add(x, y)         => s"(${x.prettyPrint} + ${y.prettyPrint})"
      case Sub(x, y)         => s"(${x.prettyPrint} - ${y.prettyPrint})"
      case Greater(x, y)     => s"(${x.prettyPrint} > ${y.prettyPrint})"
      case GreaterEq(x, y)   => s"(${x.prettyPrint} >= ${y.prettyPrint})"
      case Less(x, y)        => s"(${x.prettyPrint} < ${y.prettyPrint})"
      case LessEq(x, y)      => s"(${x.prettyPrint} <= ${y.prettyPrint})"
      case Eq(x, y)          => s"(${x.prettyPrint} == ${y.prettyPrint})"
      case Neq(x, y)         => s"(${x.prettyPrint} != ${y.prettyPrint})"
      case And(x, y)         => s"(${x.prettyPrint} && ${y.prettyPrint})"
      case Or(x, y)          => s"(${x.prettyPrint} || ${y.prettyPrint})"
      case IntLiteral(x)     => x.toString
      case BoolLiteral(b)    => b.toString
      case CharLiteral(c)    => s"'$c'"
      case StrLiteral(v)     => s""""$v""""
      case Identifier(ident) => ident
      case PairLiteral       => "null"
      case ArrayElem(i, es)  => s"$i[${es.map(_.prettyPrint).mkString(", ")}]"
      case Fst(e)            => s"fst ${e.prettyPrint}"
      case Snd(e)            => s"snd ${e.prettyPrint}"
      case ArrayLiter(es)    => s"[${es.map(_.prettyPrint).mkString(", ")}]"
      case NewPair(fst, snd) =>
        s"newpair (${fst.prettyPrint}, ${snd.prettyPrint})"
      case Call(ident, args) =>
        s"call $ident(${args.map(_.prettyPrint).mkString(", ")})"
    })

    def pos: Pos = this.pos
  }

  
  trait ParserBridgePos1[-A, +B] extends ParserBridge1[A, B] {
    def apply(x: A)(pos: Pos): B
    def apply(x: A): B = apply(x)((0,0))
    override def apply(x: Parsley[A]): Parsley[B] = pos <**> x.map(this.apply(_))
  }

  trait ParserBridgePos2[-A, -B, +C] extends ParserBridge2[A, B, C] {
      def apply(x: A, y: B)(pos: Pos): C
      def apply(x: A, y: B): C = apply(x, y)((0,0))
      def apply(x: Parsley[A], y: Parsley[B]): Parsley[C] =
          lift2((p: Pos, xy: (A, B)) => this.apply(xy._1, xy._2)(p), pos, x <~> y)
  }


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
    case TInt
    case TBool
    case TChar
    case TString
    case TArray(t: Type)
    case TPair(fst: Type, snd: Type)
    case TErasedPair

    def prettyPrint(ident: Int): String = ("\n" * ident) + (this match {
      case TInt            => "int"
      case TBool           => "bool"
      case TChar           => "char"
      case TString         => "string"
      case TArray(t)       => s"${t.prettyPrint}[]"
      case TPair(fst, snd) => s"pair(${fst.prettyPrint}, ${snd.prettyPrint})"
      case TErasedPair     => "pair"
    })
  }

  object Type {
    object TArray extends ParserBridge1[Type, Type]
    object TPair extends ParserBridge2[Type, Type, Type]
  }

  case class Program[T <: Scopeable](funcs: List[Func[T]], stmts: T)
      extends ASTLeaf {
    def prettyPrint(ident: Int): String = ???
  }

  object Program extends ParserBridge2[List[Func[Raw]], Raw, Program[Raw]] {
    def apply(x1: List[Func[Raw]], x2: Raw): Program[Raw] = Program[Raw](x1, x2)
  }

  case class Func[T <: Scopeable](
      t: Type,
      ident: String,
      params: List[Param],
      stmts: T
  ) extends ASTLeaf {
    def prettyPrint(indent: Int): String = ???
  }
  object Func extends ParserBridge4[Type, String, List[Param], Raw, Func[Raw]] {
    def apply(x1: Type, x2: String, x3: List[Param], x4: Raw): Func[Raw] =
      Func[Raw](x1, x2, x3, x4)
  }

  case class Param(t: Type, ident: String) extends ASTLeaf {
    def prettyPrint(indent: Int): String = s"${t.prettyPrint} $ident"
  }
  object Param extends ParserBridge2[Type, String, Param]

  enum Stmt[+T <: Scopeable] extends ASTLeaf {
    case Skip extends Stmt[Nothing]
    case Declare(t: Type, ident: String, rvalue: Expr) extends Stmt[Nothing]
    case Asgn(l: Expr, r: Expr) extends Stmt[Nothing]
    case Read(l: Expr) extends Stmt[Nothing]
    case Free(e: Expr) extends Stmt[Nothing]
    case Return(e: Expr) extends Stmt[Nothing]
    case Exit(e: Expr) extends Stmt[Nothing]
    case Print(e: Expr) extends Stmt[Nothing]
    case Println(e: Expr) extends Stmt[Nothing]
    case If(e: Expr, stmt1: T, stmt2: T) extends Stmt[T]
    case While(e: Expr, stmt: T) extends Stmt[T]
    case Begin(stmt: T) extends Stmt[T]

    def prettyPrint(indent: Int): String = ("\t" * indent) + (this match {
      case Skip => "skip"
      case Declare(t, ident, rvalue) =>
        s"${t.prettyPrint} $ident = ${rvalue.prettyPrint}"
      case Asgn(l, r) => s"${l.prettyPrint} = ${r.prettyPrint}"
      case Read(l)    => s"read ${l.prettyPrint}"
      case Free(e)    => s"free ${e.prettyPrint}"
      case Return(e)  => s"return ${e.prettyPrint}"
      case Exit(e)    => s"exit ${e.prettyPrint}"
      case Print(e)   => s"print ${e.prettyPrint}"
      case Println(e) => s"println ${e.prettyPrint}"
      case If(e, stmt1, stmt2) =>
        s"if ${e.prettyPrint} then ${stmt1.prettyPrint(indent + 1)} else ${stmt2.prettyPrint(indent + 1)} fi"
      case While(e, stmt) =>
        s"while ${e.prettyPrint} do ${stmt.prettyPrint(indent + 1)} done"
      case Begin(stmt) => s"begin ${stmt.prettyPrint(indent + 1)} end"
    })
  }

  object Stmt {
    object Declare extends ParserBridge3[Type, String, Expr, Stmt[Raw]]
    object Asgn extends ParserBridge2[Expr, Expr, Stmt[Raw]]
    object Read extends ParserBridge1[Expr, Stmt[Raw]]
    object Free extends ParserBridge1[Expr, Stmt[Raw]]
    object Return extends ParserBridge1[Expr, Stmt[Raw]]
    object Exit extends ParserBridge1[Expr, Stmt[Raw]]
    object Print extends ParserBridge1[Expr, Stmt[Raw]]
    object Println extends ParserBridge1[Expr, Stmt[Raw]]

    object If extends ParserBridge3[Expr, Raw, Raw, Stmt[Raw]] {
      def apply(cond: Expr, thenBranch: Raw, elseBranch: Raw): Stmt[Raw] =
        If[Raw](cond, thenBranch, elseBranch)
    }

    object While extends ParserBridge2[Expr, Raw, Stmt[Raw]] {
      def apply(cond: Expr, body: Raw): Stmt[Raw] =
        While[Raw](cond, body)
    }

    object Begin extends ParserBridge1[Raw, Stmt[Raw]] {
      def apply(body: Raw): Stmt[Raw] =
        Begin[Raw](body)
    }
  }

  type ParseTree = Program[Raw]
  type AST = Program[Scoped]
}
