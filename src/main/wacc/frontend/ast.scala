package wacc.frontend

import parsley.generic._
import scala.language.implicitConversions

object ast {
  case class Symbol(ty: Type)
  type Scope = Map[String, Symbol]

  protected sealed trait ASTLeaf {
    def prettyPrint(indent: Int): String
  } 

  protected trait Scopeable extends ASTLeaf {
    type StmtType <: Scopeable
    val stmts: List[Stmt[StmtType]]

    def prettyPrint(indent: Int): String = stmts.map(_.prettyPrint(indent)).mkString("\n")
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
    
    def <+>[T <: Scopeable](x: Stmt[T]): Scoped = Scoped(x.asInstanceOf[Stmt[Scoped]] :: s, scope)
  }

  enum Expr extends ASTLeaf {
    case Not(e: Expr, p:(Int,Int)) // !
    case Neg(e: Expr, p:(Int,Int)) // unary minus
    case Len(e: Expr, p:(Int,Int))
    case Ord(e: Expr, p:(Int,Int))
    case Chr(e: Expr, p:(Int,Int))
    case Mul(x: Expr, y: Expr, p:(Int,Int))
    case Div(x: Expr, y: Expr, p:(Int,Int))
    case Mod(x: Expr, y: Expr, p:(Int,Int))
    case Add(x: Expr, y: Expr, p:(Int,Int))
    case Sub(x: Expr, y: Expr, p:(Int,Int)) // binary minus
    case Greater(x: Expr, y: Expr, p:(Int,Int)) // >
    case GreaterEq(x: Expr, y: Expr, p:(Int,Int)) // >=
    case Less(x: Expr, y: Expr, p:(Int,Int)) // <
    case LessEq(x: Expr, y: Expr, p:(Int,Int)) // <=
    case Eq(x: Expr, y: Expr, p:(Int,Int)) // ==
    case Neq(x: Expr, y: Expr, p:(Int,Int)) // !=
    case And(x: Expr, y: Expr, p:(Int,Int)) // &&
    case Or(x: Expr, y: Expr, p:(Int,Int)) // ||
    case IntLiteral(x: Int, p:(Int,Int))
    case BoolLiteral(b: Boolean, p:(Int,Int))
    case CharLiteral(c: Char, p:(Int,Int))
    case StrLiteral(v: String, p:(Int,Int))
    case Identifier(ident: String, p:(Int,Int))
    case PairLiteral(p:(Int,Int)) // null
    case ArrayElem(i: String, es: List[Expr], p:(Int,Int))
    case Fst(e: Expr, p:(Int,Int))
    case Snd(e: Expr, p:(Int,Int))
    case ArrayLiter(es: List[Expr], p:(Int,Int))
    case NewPair(fst: Expr, snd: Expr, p:(Int,Int))
    case Call(ident: String, args: List[Expr], p:(Int,Int))

    // TODO: if parameter NOT used, replace p with _
    def prettyPrint(indent: Int): String = ("\t" * indent) + (this match {
      case Not(e,p) => s"!(${e.prettyPrint})"
      case Neg(e,p) => s"-(${e.prettyPrint})"
      case Len(e,p) => s"len ${e.prettyPrint}"
      case Ord(e,p) => s"ord ${e.prettyPrint}"
      case Chr(e,p) => s"chr ${e.prettyPrint}"
      case Mul(x, y,p) => s"(${x.prettyPrint} * ${y.prettyPrint})"
      case Div(x, y,p) => s"(${x.prettyPrint} / ${y.prettyPrint})"
      case Mod(x, y,p) => s"(${x.prettyPrint} % ${y.prettyPrint})"
      case Add(x, y,p) => s"(${x.prettyPrint} + ${y.prettyPrint})"
      case Sub(x, y,p) => s"(${x.prettyPrint} - ${y.prettyPrint})"
      case Greater(x, y,p) => s"(${x.prettyPrint} > ${y.prettyPrint})"
      case GreaterEq(x, y,p) => s"(${x.prettyPrint} >= ${y.prettyPrint})"
      case Less(x, y,p) => s"(${x.prettyPrint} < ${y.prettyPrint})"
      case LessEq(x, y,p) => s"(${x.prettyPrint} <= ${y.prettyPrint})"
      case Eq(x, y,p) => s"(${x.prettyPrint} == ${y.prettyPrint})"
      case Neq(x, y,p) => s"(${x.prettyPrint} != ${y.prettyPrint})"
      case And(x, y,p) => s"(${x.prettyPrint} && ${y.prettyPrint})"
      case Or(x, y,p) => s"(${x.prettyPrint} || ${y.prettyPrint})"
      case IntLiteral(x,p) => x.toString
      case BoolLiteral(b,p) => b.toString
      case CharLiteral(c,p) => s"'$c'"
      case StrLiteral(v,p) => s""""$v""""
      case Identifier(ident,p) => ident
      case PairLiteral(p) => "null"
      case ArrayElem(i, es,p) => s"$i[${es.map(_.prettyPrint).mkString(", ")}]"
      case Fst(e,p) => s"fst ${e.prettyPrint}"
      case Snd(e,p) => s"snd ${e.prettyPrint}"
      case ArrayLiter(es,p) => s"[${es.map(_.prettyPrint).mkString(", ")}]"
      case NewPair(fst, snd,p) => s"newpair (${fst.prettyPrint}, ${snd.prettyPrint})"
      case Call(ident, args,p) => s"call $ident(${args.map(_.prettyPrint).mkString(", ")})"
    })
  }

  object Expr {
    object Not extends ParserBridge2[Expr, (Int,Int), Expr]
    object Neg extends ParserBridge2[Expr, (Int,Int), Expr]
    object Len extends ParserBridge2[Expr, (Int,Int), Expr]
    object Ord extends ParserBridge2[Expr, (Int,Int), Expr]
    object Chr extends ParserBridge2[Expr, (Int,Int), Expr]
    object Mul extends ParserBridge3[Expr, Expr, (Int,Int), Expr]
    object Div extends ParserBridge3[Expr, Expr, (Int,Int), Expr]
    object Mod extends ParserBridge3[Expr, Expr, (Int,Int), Expr]
    object Add extends ParserBridge3[Expr, Expr, (Int,Int), Expr]
    object Sub extends ParserBridge3[Expr, Expr, (Int,Int), Expr]
    object Greater extends ParserBridge3[Expr, Expr, (Int,Int), Expr]
    object GreaterEq extends ParserBridge3[Expr, Expr, (Int,Int), Expr]
    object Less extends ParserBridge3[Expr, Expr, (Int,Int), Expr]
    object LessEq extends ParserBridge3[Expr, Expr, (Int,Int), Expr]
    object Eq extends ParserBridge3[Expr, Expr, (Int,Int), Expr]
    object Neq extends ParserBridge3[Expr, Expr, (Int,Int), Expr]
    object And extends ParserBridge3[Expr, Expr, (Int,Int), Expr]
    object Or extends ParserBridge3[Expr, Expr, (Int,Int), Expr]
    object IntLiteral extends ParserBridge2[Int, (Int,Int), Expr]
    object BoolLiteral extends ParserBridge2[Boolean, (Int,Int), Expr]
    object CharLiteral extends ParserBridge2[Char, (Int,Int), Expr]
    object StrLiteral extends ParserBridge2[String, (Int,Int), Expr]
    object Identifier extends ParserBridge2[String, (Int,Int), Expr]
    object PairLiteral extends ParserBridge1[(Int, Int), Expr]
    object ArrayElem extends ParserBridge3[String, List[Expr], (Int,Int), Expr]
    object Fst extends ParserBridge2[Expr, (Int,Int), Expr]
    object Snd extends ParserBridge2[Expr, (Int,Int), Expr]
    object ArrayLiter extends ParserBridge2[List[Expr], (Int,Int), Expr]
    object NewPair extends ParserBridge3[Expr, Expr, (Int,Int), Expr]
    object Call extends ParserBridge3[String, List[Expr], (Int,Int), Expr]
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
      case TInt => "int"
      case TBool => "bool"
      case TChar => "char"
      case TString => "string"
      case TArray(t) => s"${t.prettyPrint}[]"
      case TPair(fst, snd) => s"pair(${fst.prettyPrint}, ${snd.prettyPrint})"
      case TErasedPair => "pair"
    })
  }

  object Type {
    object TArray extends ParserBridge1[Type, Type]
    object TPair extends ParserBridge2[Type, Type, Type]
  }

  case class Program[T <: Scopeable](funcs: List[Func[T]], stmts: T) extends ASTLeaf {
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
    def apply(x1: Type, x2: String, x3: List[Param], x4: Raw): Func[Raw] = Func[Raw](x1, x2, x3, x4)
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
