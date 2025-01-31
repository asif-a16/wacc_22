package wacc.frontend

import parsley.lift._
import parsley.generic._
import parsley.Parsley

object ast {
  case class Symbol(ty: Type)
  type Scope = Map[String, Symbol]

  protected sealed trait ASTLeaf[+T <: Scopeable] {
    def prettyPrint(indent: Int): String
  } 

  abstract class Scopeable extends ASTLeaf {
    type StmtType <: Scopeable
    implicit val stmts: List[Stmt[StmtType]]

    def prettyPrint(indent: Int): String = stmts.map(_.prettyPrint(indent)).mkString("\n")
  }

  object Scopeable {
    class Raw(val _stmts: List[Stmt[Raw]]) extends Scopeable {
      type StmtType = Raw
      implicit val stmts = _stmts
    }

    case class Scoped(val _stmts: List[Stmt[Scoped]], val scope: Scope) extends Scopeable {
      type StmtType = Scoped
      implicit val stmts = _stmts
    }
  }

  trait HasScopeable[T] {
    type Inner <: Scopeable
  }

  object HasScopeable {
    type Aux[T, I <: Scopeable] = HasScopeable[T] { type Inner = I }
  }

  trait RawParserBridge[T] {
    implicit val c: HasScopeable.Aux[T, Scopeable.Raw] = new HasScopeable[T] {
      type Inner = Scopeable.Raw
    }
  }

  trait RawParserBridge2[-A, -B, C] extends RawParserBridge[C] with ParserSingletonBridge[(A, B) => C] {
    def apply(x: A, y: B)(implicit ev: HasScopeable[C]): C
    def apply(x: Parsley[A], y: Parsley[B])(implicit ev: HasScopeable[C]): Parsley[C] = lift2(this.con, x, y)
    override final def con = this.apply(_, _)
  }

  trait RawParserBridge4[-A, -B, -C, -D, E] extends RawParserBridge[E] with ParserSingletonBridge[(A, B, C, D) => E] {
    def apply(w: A, x: B, y: C, z: D)(implicit ev: HasScopeable[E]): E
    def apply(w: Parsley[A], x: Parsley[B], y: Parsley[C], z: Parsley[D])(implicit ev: HasScopeable[E]): Parsley[E] = lift4(this.con, w, x, y, z)
    override final def con = this.apply(_, _, _, _)
  }

  enum Expr extends ASTLeaf {
    case Not(e: Expr) // !
    case Neg(e: Expr) // unary minus
    case Len(e: Expr)
    case Ord(e: Expr)
    case Chr(e: Expr)
    case Mul(x: Expr, y: Expr)
    case Div(x: Expr, y: Expr)
    case Mod(x: Expr, y: Expr)
    case Add(x: Expr, y: Expr)
    case Sub(x: Expr, y: Expr) // binary minus
    case Greater(x: Expr, y: Expr) // >
    case GreaterEq(x: Expr, y: Expr) // >=
    case Less(x: Expr, y: Expr) // <
    case LessEq(x: Expr, y: Expr) // <=
    case Eq(x: Expr, y: Expr) // ==
    case Neq(x: Expr, y: Expr) // !=
    case And(x: Expr, y: Expr) // &&
    case Or(x: Expr, y: Expr) // ||

    // atom
    case IntLiteral(x: Int)
    case BoolLiteral(b: Boolean)
    case CharLiteral(c: Char)
    case StrLiteral(v: String)
    case Identifier(ident: String)
    case PairLiteral // null
    case ArrayElem(i: String, es: List[Expr])

    case Fst(e: Expr)
    case Snd(e: Expr)

    case ArrayLiter(es: List[Expr])
    case NewPair(fst: Expr, snd: Expr)
    case Call(ident: String, args: List[Expr])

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
      case PairLiteral => "null"
      case ArrayElem(i, es) => s"$i[${es.map(_.prettyPrint).mkString(", ")}]"
      case Fst(e) => s"fst ${e.prettyPrint}"
      case Snd(e) => s"snd ${e.prettyPrint}"
      case ArrayLiter(es) => s"[${es.map(_.prettyPrint).mkString(", ")}]"
      case NewPair(fst, snd) => s"newpair (${fst.prettyPrint}, ${snd.prettyPrint})"
      case Call(ident, args) => s"call $ident(${args.map(_.prettyPrint).mkString(", ")})"
    })
  }

  object Expr {
    object Not extends ParserBridge1[Expr, Expr]
    object Neg extends ParserBridge1[Expr, Expr]
    object Len extends ParserBridge1[Expr, Expr]
    object Ord extends ParserBridge1[Expr, Expr]
    object Chr extends ParserBridge1[Expr, Expr]
    object Mul extends ParserBridge2[Expr, Expr, Expr]
    object Div extends ParserBridge2[Expr, Expr, Expr]
    object Mod extends ParserBridge2[Expr, Expr, Expr]
    object Add extends ParserBridge2[Expr, Expr, Expr]
    object Sub extends ParserBridge2[Expr, Expr, Expr]
    object Greater extends ParserBridge2[Expr, Expr, Expr]
    object GreaterEq extends ParserBridge2[Expr, Expr, Expr]
    object Less extends ParserBridge2[Expr, Expr, Expr]
    object LessEq extends ParserBridge2[Expr, Expr, Expr]
    object Eq extends ParserBridge2[Expr, Expr, Expr]
    object Neq extends ParserBridge2[Expr, Expr, Expr]
    object And extends ParserBridge2[Expr, Expr, Expr]
    object Or extends ParserBridge2[Expr, Expr, Expr]

    object IntLiteral extends ParserBridge1[Int, Expr]
    object BoolLiteral extends ParserBridge1[Boolean, Expr]
    object CharLiteral extends ParserBridge1[Char, Expr]
    object StrLiteral extends ParserBridge1[String, Expr]
    object Identifier extends ParserBridge1[String, Expr]
    object ArrayElem extends ParserBridge2[String, List[Expr], Expr]

    object Fst extends ParserBridge1[Expr, Expr]
    object Snd extends ParserBridge1[Expr, Expr]

    object ArrayLiter extends ParserBridge1[List[Expr], Expr]
    object NewPair extends ParserBridge2[Expr, Expr, Expr]
    object Call extends ParserBridge2[String, List[Expr], Expr]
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
  object Program extends RawParserBridge2[List[Func[Scopeable.Raw]], Scopeable.Raw, Program[Scopeable.Raw]] {
    def apply(functions: List[Func[Scopeable.Raw]], statements: Scopeable.Raw)(implicit ev: HasScopeable[Program[Scopeable.Raw]]): Program[Scopeable.Raw] =
      Program[Scopeable.Raw](functions, statements)
  }

  case class Func[T <: Scopeable](
      t: Type,
      ident: String,
      params: List[Param],
      stmts: T
  ) extends ASTLeaf {
    def prettyPrint(indent: Int): String = ???
  }

  object Func extends RawParserBridge4[Type, String, List[Param], Scopeable.Raw, Func[Scopeable.Raw]] {
    def apply(x1: Type, x2: String, x3: List[Param], x4: Scopeable.Raw)(implicit ev: HasScopeable[Func[Scopeable.Raw]]) =
      Func[Scopeable.Raw](x1, x2, x3, x4)
  }

  case class Param(t: Type, ident: String) extends ASTLeaf {
    def prettyPrint(indent: Int): String = s"${t.prettyPrint} $ident"
  }
  object Param extends ParserBridge2[Type, String, Param]

  enum Stmt[+T <: Scopeable] extends ASTLeaf[T] {
    case Skip extends Stmt[Nothing]
    case Declare(t: Type, ident: String, rvalue: Expr) extends Stmt[Nothing]
    case Asgn(l: Expr, r: Expr) extends Stmt[Nothing]
    case Read(l: Expr) extends Stmt[Nothing]
    case Free(e: Expr) extends Stmt[Nothing]
    case Return(e: Expr) extends Stmt[Nothing]
    case Exit(e: Expr) extends Stmt[Nothing]
    case Print(e: Expr) extends Stmt[Nothing]
    case Println(e: Expr) extends Stmt[Nothing]
    case If[T <: Scopeable](e: Expr, stmt1: T, stmt2: T) extends Stmt[T]
    case While[T <: Scopeable](e: Expr, stmt: T) extends Stmt[T]
    case Begin[T <: Scopeable](stmt: T) extends Stmt[T]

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
    object Declare extends ParserBridge3[Type, String, Expr, Stmt[Scopeable.Raw]]
    object Asgn extends ParserBridge2[Expr, Expr, Stmt[Scopeable.Raw]]
    object Read extends ParserBridge1[Expr, Stmt[Scopeable.Raw]]
    object Free extends ParserBridge1[Expr, Stmt[Scopeable.Raw]]
    object Return extends ParserBridge1[Expr, Stmt[Scopeable.Raw]]
    object Exit extends ParserBridge1[Expr, Stmt[Scopeable.Raw]]
    object Print extends ParserBridge1[Expr, Stmt[Scopeable.Raw]]
    object Println extends ParserBridge1[Expr, Stmt[Scopeable.Raw]]

    object If extends ParserBridge3[Expr, Scopeable.Raw, Scopeable.Raw, Stmt[Scopeable.Raw]] {
      def apply(cond: Expr, thenBranch: Scopeable.Raw, elseBranch: Scopeable.Raw): Stmt[Scopeable.Raw] =
        If[Scopeable.Raw](cond, thenBranch, elseBranch)
    }

    object While extends ParserBridge2[Expr, Scopeable.Raw, Stmt[Scopeable.Raw]] {
      def apply(cond: Expr, body: Scopeable.Raw): Stmt[Scopeable.Raw] =
        While[Scopeable.Raw](cond, body)
    }

    object Begin extends ParserBridge1[Scopeable.Raw, Stmt[Scopeable.Raw]] {
      def apply(body: Scopeable.Raw): Stmt[Scopeable.Raw] =
        Begin[Scopeable.Raw](body)
    }
  }

  type ParseTree = Program[Scopeable.Raw]
  type AST = Program[Scopeable.Scoped]
}
