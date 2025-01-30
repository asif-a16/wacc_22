package wacc.frontend.parser

import parsley.generic
import parsley.lift._
import parsley.generic.ParserSingletonBridge
import parsley.Parsley
import wacc.frontend.parser.parse_tree._

object parse_tree {
  case class Symbol(ty: Type)
  case class Scope(table: scala.collection.mutable.Map[String, Symbol]) {
    def add(ident: String, symbol: Symbol): Scope = {
      val newTable = table + (ident -> symbol)
      this.copy(table = newTable)
    }
  }

  trait Scopeable {
    type StmtType <: Scopeable
    implicit val stmts: List[Stmt[StmtType]]
  }

  object Scopeable {
    class Raw(val stmts: List[Stmt[Raw]]) extends Scopeable {
      type StmtType = Raw
    }

    class Scoped(val stmts: List[Stmt[Scoped]], scope: Scope) extends Scopeable {
      type StmtType = Scoped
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

  enum Expr {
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
  }

  object Expr {
    import generic._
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

    object IntLiteral extends ParserBridge1[Int, Expr] {
      override def labels: List[String] = List("integer literal")
    }
    object BoolLiteral extends ParserBridge1[Boolean, Expr] {
      override def labels: List[String] = List("boolean literal")
    }
    object CharLiteral extends ParserBridge1[Char, Expr] {
      override def labels: List[String] = List("character literal")
    }
    object StrLiteral extends ParserBridge1[String, Expr] {
      override def labels: List[String] = List("string literal")
    }
    object Identifier extends ParserBridge1[String, Expr]
    object ArrayElem extends ParserBridge2[String, List[Expr], Expr]

    object Fst extends ParserBridge1[Expr, Expr]
    object Snd extends ParserBridge1[Expr, Expr]

    object ArrayLiter extends ParserBridge1[List[Expr], Expr]
    object NewPair extends ParserBridge2[Expr, Expr, Expr]
    object Call extends ParserBridge2[String, List[Expr], Expr]
  }

  enum Type {
    case TInt
    case TBool
    case TChar
    case TString
    case TArray(t: Type)
    case TPair(fst: Type, snd: Type)
    case TErasedPair
  }

  object Type {
    object TArray extends generic.ParserBridge1[Type, Type]
    object TPair extends generic.ParserBridge2[Type, Type, Type]
  }

  case class Program[T <: Scopeable](funcs: List[Func[T]], stmts: List[Stmt[T]])
  object Program extends RawParserBridge2[List[Func[Scopeable.Raw]], List[Stmt[Scopeable.Raw]], Program[Scopeable.Raw]] {
    def apply(functions: List[Func[Scopeable.Raw]], statements: List[Stmt[Scopeable.Raw]])(implicit ev: HasScopeable[Program[Scopeable.Raw]]): Program[Scopeable.Raw] =
      Program[Scopeable.Raw](functions, statements)
  }

  case class Func[T <: Scopeable](
      t: Type,
      ident: String,
      params: List[Param],
      stmts: List[Stmt[T]]
  )

  object Func extends RawParserBridge4[Type, String, List[Param], List[Stmt[Scopeable.Raw]], Func[Scopeable.Raw]] {
    def apply(x1: Type, x2: String, x3: List[Param], x4: List[Stmt[Scopeable.Raw]])(implicit ev: HasScopeable[Func[Scopeable.Raw]]) =
      Func[Scopeable.Raw](x1, x2, x3, x4)
  }

  case class Param(t: Type, ident: String)
  object Param extends generic.ParserBridge2[Type, String, Param]

  enum Stmt[+T <: Scopeable] {
    case Skip extends Stmt[Nothing]
    case Declare(t: Type, ident: String, rvalue: Expr) extends Stmt[Nothing]
    case Asgn(l: Expr, r: Expr) extends Stmt[Nothing]
    case Read(l: Expr) extends Stmt[Nothing]
    case Free(e: Expr) extends Stmt[Nothing]
    case Return(e: Expr) extends Stmt[Nothing]
    case Exit(e: Expr) extends Stmt[Nothing]
    case Print(e: Expr) extends Stmt[Nothing]
    case Println(e: Expr) extends Stmt[Nothing]
    case If[T <: Scopeable](e: Expr, stmt1: List[Stmt[T]], stmt2: List[Stmt[T]]) extends Stmt[T]
    case While[T <: Scopeable](e: Expr, stmt: List[Stmt[T]]) extends Stmt[T]
    case Begin[T <: Scopeable](stmt: List[Stmt[T]]) extends Stmt[T]
  }

  object Stmt {
    import generic._
    type StmtRaw = Stmt[Scopeable.Raw]
    type StmtList = List[StmtRaw]

    object Declare extends ParserBridge3[Type, String, Expr, StmtRaw]
    object Asgn extends ParserBridge2[Expr, Expr, StmtRaw]
    object Read extends ParserBridge1[Expr, StmtRaw]
    object Free extends ParserBridge1[Expr, StmtRaw]
    object Return extends ParserBridge1[Expr, StmtRaw]
    object Exit extends ParserBridge1[Expr, StmtRaw]
    object Print extends ParserBridge1[Expr, StmtRaw]
    object Println extends ParserBridge1[Expr, StmtRaw]

    object If extends ParserBridge3[Expr, StmtList, StmtList, StmtRaw] {
      def apply(cond: Expr, thenBranch: StmtList, elseBranch: StmtList): StmtRaw =
        If[Scopeable.Raw](cond, thenBranch, elseBranch)
    }

    object While extends ParserBridge2[Expr, StmtList, StmtRaw] {
      def apply(cond: Expr, body: StmtList): StmtRaw =
        While[Scopeable.Raw](cond, body)
    }

    object Begin extends ParserBridge1[StmtList, StmtRaw] {
      def apply(body: StmtList): StmtRaw =
        Begin[Scopeable.Raw](body)
    }
  }
}
