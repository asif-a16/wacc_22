package wacc.frontend

import scala.language.implicitConversions
import wacc.util.bridges._
import parsley.generic._
import wacc.frontend.ast.Expr.Literal

/** Contains the abstract syntax tree (AST) definitions for the WACC language.
  */
object ast {

  /** Represents a symbol in the symbol table.
    */
  sealed trait Symbol {
    val ty: Type.Type
  }

  object Symbol {

    /** Represents a variable symbol.
      * @param ty
      *   The type of the variable.
      */
    case class Variable(ty: Type.Type, val value: Option[Literal] = None)
        extends Symbol

    /** Represents a function symbol.
      * @param ty
      *   The return type of the function.
      * @param params
      *   The list of parameter types of the function.
      */
    case class Function(ty: Type.Type, params: List[Type.Type]) extends Symbol
  }

  /** Type alias for the symbol table.
    */
  type SymbolTable = (Map[Ident, Symbol.Variable], Map[Ident, Symbol.Function])

  /** Prints the entire symbol table.
    * @param table
    *   The symbol table to print.
    * @return
    *   The string representation of the symbol table.
    */
  def printSymbolTable(table: SymbolTable): String = {
    val variables = table._1
      .map { case (ident, variable) =>
        s"${ident.prettyPrint(0)}: ${variable.ty.prettyPrint(0)}"
      }
      .mkString("\n")

    val functions = table._2
      .map { case (ident, function) =>
        val params = function.params.map(_.prettyPrint(0)).mkString(", ")
        s"${ident.prettyPrint(0)}: ${function.ty.prettyPrint(0)}($params)"
      }
      .mkString("\n")

    s"Variables:\n$variables\n\nFunctions:\n$functions"
  }

  /** Provides additional operations for the symbol table.
    * @param x
    *   The symbol table.
    */
  extension (x: SymbolTable) {

    /** Merges two symbol tables.
      * @param y
      *   The symbol table to merge with.
      * @return
      *   The merged symbol table.
      */
    def merge(y: SymbolTable): SymbolTable = (x._1 ++ y._1, x._2 ++ y._2)

    /** Adds a variable to the symbol table.
      * @param y
      *   The variable to add.
      * @return
      *   The updated symbol table.
      */
    def +(y: (Ident, Symbol.Variable)): SymbolTable = (x._1 + y, x._2)
  }

  /** Represents a leaf node in the AST.
    */
  protected sealed trait ASTLeaf {

    /** Pretty prints the node.
      * @param i
      *   The indentation level.
      * @return
      *   The pretty printed string.
      */
    def prettyPrint(i: Int): String

    val pos: Pos = (0, 0)
  }

  /** Represents a node in the AST that can contain a symbol table.
    */
  protected trait SymbolTableable extends ASTLeaf {
    type StmtType <: SymbolTableable

    /** List of statements in the node.
      */
    val stmts: List[Stmt.Stmt[StmtType]]

    def prettyPrint(i: Int): String =
      stmts.map(_.prettyPrint(i)).mkString(";\n")
  }

  /** Represents a raw AST node. This node does not contain a symbol table.
    * @param stmts
    *   The list of statements in the node.
    * @param pos
    *   The position of the node.
    */
  case class Raw(stmts: List[Stmt.Stmt[Raw]])(override val pos: Pos)
      extends SymbolTableable {
    type StmtType = Raw
  }

  object Raw extends ParserBridgePos1[List[Stmt.Stmt[Raw]], Raw] {
    given convertRawToList: Conversion[Raw, List[Stmt.Stmt[Raw]]] = raw =>
      raw.stmts
  }

  /** Represents an AST node with a symbol table.
    * @param stmts
    *   The list of statements in the node.
    * @param table
    *   The symbol table of the node.
    */
  case class SymbolTabled(
      stmts: List[Stmt.Stmt[SymbolTabled]],
      table: SymbolTable
  ) extends SymbolTableable {
    type StmtType = SymbolTabled

    /** Adds a statement to the node.
      * @param x
      *   The statement to add.
      * @return
      *   The updated node.
      */
    def <+>[T <: SymbolTableable](x: Stmt.Stmt[T]): SymbolTabled =
      SymbolTabled(x.asInstanceOf[Stmt.Stmt[SymbolTabled]] :: stmts, table)

    /** Adds a statement to the node.
      * @param x
      *   The statement to add.
      * @return
      *   The updated node.
      */
    def :+[T <: SymbolTableable](x: Stmt.Stmt[T]): SymbolTabled =
      SymbolTabled(stmts :+ x.asInstanceOf[Stmt.Stmt[SymbolTabled]], table)

    /** Adds a statement to the node.
      * @param x
      *   The statement to add.
      * @return
      *   The updated node.
      */
    def ++[T <: SymbolTableable](x: SymbolTabled): SymbolTabled =
      SymbolTabled(stmts ++ x.stmts, table `merge` x.table)
  }

  /** Represents an identifier in the AST.
    * @param ident
    *   The identifier string.
    * @param pos
    *   The position of the identifier.
    */
  case class Ident(ident: String)(override val pos: Pos) extends ASTLeaf {
    override def prettyPrint(i: Int): String = ident
  }
  object Ident extends ParserBridgePos1[String, Ident]

  object Expr {

    /** Represents an expression in the AST.
      */
    sealed trait Expr extends ASTLeaf {
      def prettyPrint(i: Int): String = this match {
        case Not(e)        => s"!(${e.prettyPrint(i)})"
        case Neg(e)        => s"-(${e.prettyPrint(i)})"
        case Len(e)        => s"len ${e.prettyPrint(i)}"
        case Ord(e)        => s"ord ${e.prettyPrint(i)}"
        case Chr(e)        => s"chr ${e.prettyPrint(i)}"
        case Mul(x, y)     => s"(${x.prettyPrint(i)} * ${y.prettyPrint(i)})"
        case Div(x, y)     => s"(${x.prettyPrint(i)} / ${y.prettyPrint(i)})"
        case Mod(x, y)     => s"(${x.prettyPrint(i)} % ${y.prettyPrint(i)})"
        case Add(x, y)     => s"(${x.prettyPrint(i)} + ${y.prettyPrint(i)})"
        case Sub(x, y)     => s"(${x.prettyPrint(i)} - ${y.prettyPrint(i)})"
        case Greater(x, y) => s"(${x.prettyPrint(i)} > ${y.prettyPrint(i)})"
        case GreaterEq(x, y) =>
          s"(${x.prettyPrint(i)} >= ${y.prettyPrint(i)})"
        case Less(x, y)     => s"(${x.prettyPrint(i)} < ${y.prettyPrint(i)})"
        case LessEq(x, y)   => s"(${x.prettyPrint(i)} <= ${y.prettyPrint(i)})"
        case Eq(x, y)       => s"(${x.prettyPrint(i)} == ${y.prettyPrint(i)})"
        case Neq(x, y)      => s"(${x.prettyPrint(i)} != ${y.prettyPrint(i)})"
        case And(x, y)      => s"(${x.prettyPrint(i)} && ${y.prettyPrint(i)})"
        case Or(x, y)       => s"(${x.prettyPrint(i)} || ${y.prettyPrint(i)})"
        case IntLiteral(x)  => x.toString
        case BoolLiteral(b) => b.toString
        case CharLiteral(c) => s"'$c'"
        case StrLiteral(v)  => s""""$v""""
        case Identifier(ident) => ident.prettyPrint(i)
        case PairLiteral(_)    => "null"
        case ArrayElem(x, es) =>
          s"$x[${es.map(_.prettyPrint(i)).mkString(", ")}]"
        case Fst(e)         => s"fst ${e.prettyPrint(i)}"
        case Snd(e)         => s"snd ${e.prettyPrint(i)}"
        case ArrayLiter(es) => s"[${es.map(_.prettyPrint(i)).mkString(", ")}]"
        case NewPair(fst, snd) =>
          s"newpair (${fst.prettyPrint(i)}, ${snd.prettyPrint(i)})"
        case Call(ident, args) =>
          s"call $ident(${args.map(_.prettyPrint(i)).mkString(", ")})"
        case _ => ""
      }
    }

    /** Represents a binary operation in the AST.
      */
    sealed trait BinOp extends Expr {
      val left: Expr
      val right: Expr
    }

    /** Represents a simple binary operation in the AST.
      */
    sealed trait SimpleBinOp extends BinOp {
      val expectedType: Type.Type
      val leftType: Type.Type
      val rightType: Type.Type
    }

    /** Represents an arithmetic binary operation in the AST.
      */
    sealed trait ArithmeticBinOp extends SimpleBinOp {
      val expectedType = Type.TInt(pos)
      val leftType = Type.TInt(pos)
      val rightType = Type.TInt(pos)
    }

    /** Represents a boolean binary operation in the AST.
      */
    sealed trait BooleanBinOp extends SimpleBinOp {
      val expectedType = Type.TBool(pos)
      val leftType = Type.TBool(pos)
      val rightType = Type.TBool(pos)
    }

    /** Represents a comparison binary operation in the AST.
      */
    sealed trait ComparisonBinOp extends BinOp {
      var t: Option[Type.Type] = None
    }

    /** Represents an equality binary operation in the AST.
      */
    sealed trait EqualityBinOp extends BinOp {
      var t: Option[Type.Type] = None
    }

    /** Represents a unary operation in the AST.
      */
    sealed trait UnaryOp extends Expr {
      val e: Expr
      val input: Type.Type
      val output: Type.Type
    }

    /** Represents a literal value in the AST.
      * @param t
      *   The type of the literal.
      */
    abstract class Literal(val t: Type.Type) extends Expr

    /** Represents a logical NOT operation in the AST.
      * @param e
      *   The expression to negate.
      * @param pos
      *   The position of the operation.
      */
    case class Not(e: Expr)(override val pos: Pos) extends UnaryOp {
      val input = Type.TBool(pos)
      val output = Type.TBool(pos)
    }

    /** Represents a negation operation in the AST.
      * @param e
      *   The expression to negate.
      * @param pos
      *   The position of the operation.
      */
    case class Neg(e: Expr)(override val pos: Pos) extends UnaryOp {
      val input = Type.TInt(pos)
      val output = Type.TInt(pos)
    }

    /** Represents a length operation in the AST.
      * @param e
      *   The expression to get the length of.
      * @param pos
      *   The position of the operation.
      */
    case class Len(e: Expr)(override val pos: Pos) extends UnaryOp {
      val input = Type.TArray(Type.TUnknown(pos))(pos)
      val output = Type.TInt(pos)
    }

    /** Represents an ordinal operation in the AST.
      * @param e
      *   The expression to get the ordinal value of.
      * @param pos
      *   The position of the operation.
      */
    case class Ord(e: Expr)(override val pos: Pos) extends UnaryOp {
      val input = Type.TChar(pos)
      val output = Type.TInt(pos)
    }

    /** Represents a character operation in the AST.
      * @param e
      *   The expression to get the character value of.
      * @param pos
      *   The position of the operation.
      */
    case class Chr(e: Expr)(override val pos: Pos) extends UnaryOp {
      val input = Type.TInt(pos)
      val output = Type.TChar(pos)
    }

    /** Represents a multiplication operation in the AST.
      * @param left
      *   The left operand.
      * @param right
      *   The right operand.
      * @param pos
      *   The position of the operation.
      */
    case class Mul(left: Expr, right: Expr)(override val pos: Pos)
        extends ArithmeticBinOp

    /** Represents a division operation in the AST.
      * @param left
      *   The left operand.
      * @param right
      *   The right operand.
      * @param pos
      *   The position of the operation.
      */
    case class Div(left: Expr, right: Expr)(override val pos: Pos)
        extends ArithmeticBinOp

    /** Represents a modulo operation in the AST.
      * @param left
      *   The left operand.
      * @param right
      *   The right operand.
      * @param pos
      *   The position of the operation.
      */
    case class Mod(left: Expr, right: Expr)(override val pos: Pos)
        extends ArithmeticBinOp

    /** Represents an addition operation in the AST.
      * @param left
      *   The left operand.
      * @param right
      *   The right operand.
      * @param pos
      *   The position of the operation.
      */
    case class Add(left: Expr, right: Expr)(override val pos: Pos)
        extends ArithmeticBinOp

    /** Represents a subtraction operation in the AST.
      * @param left
      *   The left operand.
      * @param right
      *   The right operand.
      * @param pos
      *   The position of the operation.
      */
    case class Sub(left: Expr, right: Expr)(override val pos: Pos)
        extends ArithmeticBinOp

    /** Represents a greater-than comparison in the AST.
      * @param left
      *   The left operand.
      * @param right
      *   The right operand.
      * @param pos
      *   The position of the operation.
      */
    case class Greater(left: Expr, right: Expr)(override val pos: Pos)
        extends ComparisonBinOp

    /** Represents a greater-than-or-equal comparison in the AST.
      * @param left
      *   The left operand.
      * @param right
      *   The right operand.
      * @param pos
      *   The position of the operation.
      */
    case class GreaterEq(left: Expr, right: Expr)(override val pos: Pos)
        extends ComparisonBinOp

    /** Represents a less-than comparison in the AST.
      * @param left
      *   The left operand.
      * @param right
      *   The right operand.
      * @param pos
      *   The position of the operation.
      */
    case class Less(left: Expr, right: Expr)(override val pos: Pos)
        extends ComparisonBinOp

    /** Represents a less-than-or-equal comparison in the AST.
      * @param left
      *   The left operand.
      * @param right
      *   The right operand.
      * @param pos
      *   The position of the operation.
      */
    case class LessEq(left: Expr, right: Expr)(override val pos: Pos)
        extends ComparisonBinOp

    /** Represents an equality comparison in the AST.
      * @param left
      *   The left operand.
      * @param right
      *   The right operand.
      * @param pos
      *   The position of the operation.
      */
    case class Eq(left: Expr, right: Expr)(override val pos: Pos)
        extends EqualityBinOp

    /** Represents an inequality comparison in the AST.
      * @param left
      *   The left operand.
      * @param right
      *   The right operand.
      * @param pos
      *   The position of the operation.
      */
    case class Neq(left: Expr, right: Expr)(override val pos: Pos)
        extends EqualityBinOp

    /** Represents a logical AND operation in the AST.
      * @param left
      *   The left operand.
      * @param right
      *   The right operand.
      * @param pos
      *   The position of the operation.
      */
    case class And(left: Expr, right: Expr)(override val pos: Pos)
        extends BooleanBinOp

    /** Represents a logical OR operation in the AST.
      * @param left
      *   The left operand.
      * @param right
      *   The right operand.
      * @param pos
      *   The position of the operation.
      */
    case class Or(left: Expr, right: Expr)(override val pos: Pos)
        extends BooleanBinOp

    /** Represents an integer literal in the AST.
      * @param x
      *   The integer value.
      * @param pos
      *   The position of the literal.
      */
    case class IntLiteral(x: Int)(override val pos: Pos)
        extends Literal(Type.TInt(pos))

    /** Represents a boolean literal in the AST.
      * @param b
      *   The boolean value.
      * @param pos
      *   The position of the literal.
      */
    case class BoolLiteral(b: Boolean)(override val pos: Pos)
        extends Literal(Type.TBool(pos))

    /** Represents a character literal in the AST.
      * @param c
      *   The character value.
      * @param pos
      *   The position of the literal.
      */
    case class CharLiteral(c: Char)(override val pos: Pos)
        extends Literal(Type.TChar(pos))

    /** Represents a string literal in the AST.
      * @param v
      *   The string value.
      * @param pos
      *   The position of the literal.
      */
    case class StrLiteral(v: String)(override val pos: Pos)
        extends Literal(Type.TString(pos))

    /** Represents an identifier expression in the AST.
      * @param ident
      *   The identifier.
      * @param pos
      *   The position of the identifier.
      */
    case class Identifier(ident: Ident)(override val pos: Pos) extends Expr

    /** Represents a pair literal in the AST.
      * @param pos
      *   The position of the literal.
      */
    case class PairLiteral(override val pos: Pos) extends Expr

    /** Represents an array element access in the AST.
      * @param i
      *   The identifier of the array.
      * @param es
      *   The list of index expressions.
      * @param pos
      *   The position of the access.
      */
    case class ArrayElem(i: Ident, es: List[Expr])(override val pos: Pos)
        extends Expr

    /** Represents a first element access of a pair in the AST.
      * @param e
      *   The pair expression.
      * @param pos
      *   The position of the access.
      */
    case class Fst(e: Expr)(override val pos: Pos) extends Expr

    /** Represents a second element access of a pair in the AST.
      * @param e
      *   The pair expression.
      * @param pos
      *   The position of the access.
      */
    case class Snd(e: Expr)(override val pos: Pos) extends Expr

    /** Represents an array literal in the AST.
      * @param es
      *   The list of element expressions.
      * @param pos
      *   The position of the literal.
      */
    case class ArrayLiter(es: List[Expr])(override val pos: Pos) extends Expr

    /** Represents a new pair creation in the AST.
      * @param fst
      *   The first element expression.
      * @param snd
      *   The second element expression.
      * @param pos
      *   The position of the creation.
      */
    case class NewPair(fst: Expr, snd: Expr)(override val pos: Pos) extends Expr

    /** Represents a function call in the AST.
      * @param ident
      *   The identifier of the function.
      * @param args
      *   The list of argument expressions.
      * @param pos
      *   The position of the call.
      */
    case class Call(ident: Ident, args: List[Expr])(override val pos: Pos)
        extends Expr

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
    object PairLiteral extends ParserBridgePos0[Expr]
    object Identifier extends ParserBridgePos1[Ident, Expr]
    object ArrayElem extends ParserBridgePos2[Ident, List[Expr], Expr]
    object Fst extends ParserBridgePos1[Expr, Expr]
    object Snd extends ParserBridgePos1[Expr, Expr]
    object ArrayLiter extends ParserBridgePos1[List[Expr], Expr]
    object NewPair extends ParserBridgePos2[Expr, Expr, Expr]
    object Call extends ParserBridgePos2[Ident, List[Expr], Expr]
  }

  object Type {

    /** Represents a type in the AST.
      */
    sealed trait Type extends ASTLeaf {
      def prettyPrint(i: Int): String =
        this match {
          case TInt(_)    => "int"
          case TBool(_)   => "bool"
          case TChar(_)   => "char"
          case TString(_) => "string"
          case TArray(t) =>
            getNDimensionalUnknown(t) match {
              case -1 => s"${t.prettyPrint(i)}[]"
              case n  => s"$n-dimensional array"
            }
          case TPair(fst, snd) =>
            s"pair(${fst.prettyPrint(i)}, ${snd.prettyPrint(i)})"
          case TErasedPair => "pair"
          case TUnknown(_) => "unknown"
          case TFreeable   => "pair or array"
          case TErased     => "erased"
        }

      def getNDimensionalUnknown(t: Type): Int = t match {
        case TUnknown(_) => 1
        case TArray(inner) =>
          val n = getNDimensionalUnknown(inner)
          if (n > 0) n + 1 else -1
        case _ => -1
      }
    }

    def isPrimitive(t: Type): Boolean = t match {
      case TInt(_) | TBool(_) | TChar(_) => true
      case _                             => false
    }

    /** Represents an integer type in the AST.
      * @param pos
      *   The position of the type.
      */
    case class TInt(override val pos: Pos) extends Type

    /** Represents a boolean type in the AST.
      * @param pos
      *   The position of the type.
      */
    case class TBool(override val pos: Pos) extends Type

    /** Represents a character type in the AST.
      * @param pos
      *   The position of the type.
      */
    case class TChar(override val pos: Pos) extends Type

    /** Represents a string type in the AST.
      * @param pos
      *   The position of the type.
      */
    case class TString(override val pos: Pos) extends Type

    /** Represents an array type in the AST.
      * @param t
      *   The element type of the array.
      * @param pos
      *   The position of the type.
      */
    case class TArray(t: Type)(override val pos: Pos) extends Type

    /** Represents a pair type in the AST.
      * @param fst
      *   The type of the first element.
      * @param snd
      *   The type of the second element.
      * @param pos
      *   The position of the type.
      */
    case class TPair(fst: Type, snd: Type)(override val pos: Pos) extends Type

    /** Represents an erased pair type in the AST.
      */
    case object TErasedPair extends Type

    /** Represents an unknown type in the AST.
      * @param pos
      *   The position of the type.
      */
    case class TUnknown(override val pos: Pos) extends Type

    /** Represents a freeable type in the AST.
      */
    case object TFreeable extends Type

    /** Represents an erased type in the AST.
      */
    case object TErased extends Type

    object TInt extends ParserBridgePos0[Type]
    object TBool extends ParserBridgePos0[Type]
    object TChar extends ParserBridgePos0[Type]
    object TString extends ParserBridgePos0[Type]
    object TArray extends ParserBridgePos1[Type, Type]
    object TPair extends ParserBridgePos2[Type, Type, Type]
    object TUnknown extends ParserBridgePos0[Type]
  }

  /** Represents a program in the AST.
    * @param funcs
    *   The list of functions in the program.
    * @param stmts
    *   The list of statements in the program.
    */
  case class Program[T <: SymbolTableable](funcs: List[Func[T]], stmts: T)
      extends ASTLeaf {
    def prettyPrint(i: Int): String =
      s"begin\n${funcs.map(f => f.prettyPrint(i + 1)).mkString("\n")}\n${stmts
          .prettyPrint(i + 1)}\nend"
  }

  object Program extends ParserBridge2[List[Func[Raw]], Raw, Program[Raw]] {
    def apply(x1: List[Func[Raw]], x2: Raw): Program[Raw] = Program[Raw](x1, x2)
  }

  /** Represents a function in the AST.
    * @param t
    *   The return type of the function.
    * @param ident
    *   The identifier of the function.
    * @param params
    *   The list of parameters of the function.
    * @param stmts
    *   The list of statements in the function.
    * @param pos
    *   The position of the function.
    */
  case class Func[T <: SymbolTableable](
      t: Type.Type,
      ident: Ident,
      params: List[Param],
      stmts: T
  )(override val pos: Pos)
      extends ASTLeaf {
    def prettyPrint(i: Int): String = {
      val paramStr = params.map(_.prettyPrint(i)).mkString(", ")
      s"${t.prettyPrint(i)} ${ident.prettyPrint(i)}($paramStr) is\n${stmts.prettyPrint(i)}"
    }
  }
  object Func
      extends ParserBridgePos4[Type.Type, Ident, List[Param], Raw, Func[Raw]] {
    def apply(x1: Type.Type, x2: Ident, x3: List[Param], x4: Raw)(
        pos: Pos
    ): Func[Raw] = Func[Raw](x1, x2, x3, x4)(pos)
  }

  /** Represents a parameter in the AST.
    * @param t
    *   The type of the parameter.
    * @param ident
    *   The identifier of the parameter.
    * @param pos
    *   The position of the parameter.
    */
  case class Param(t: Type.Type, ident: Ident)(override val pos: Pos)
      extends ASTLeaf {
    def prettyPrint(i: Int): String = s"${t.prettyPrint(i)} $ident"
  }
  object Param extends ParserBridgePos2[Type.Type, Ident, Param]

  object Stmt {

    import Type._
    import Expr._

    /** Represents a statement in the AST.
      */
    sealed trait Stmt[+T <: SymbolTableable] extends ASTLeaf {
      def prettyPrint(i: Int): String =
        ("\t" * i) + (this match {
          case Skip => "skip"
          case Declare(t, ident, rvalue) =>
            s"${t.prettyPrint(i)} ${ident.prettyPrint(i)} = ${rvalue.prettyPrint(i)}"
          case Asgn(l, r) => s"${l.prettyPrint(i)} = ${r.prettyPrint(i)}"
          case Read(l)    => s"read ${l.prettyPrint(i)}"
          case Free(e)    => s"free ${e.prettyPrint(i)}"
          case Return(e)  => s"return ${e.prettyPrint(i)}"
          case Exit(e)    => s"exit ${e.prettyPrint(i)}"
          case Print(e)   => s"print ${e.prettyPrint(i)}"
          case Println(e) => s"println ${e.prettyPrint(i)}"
          case If(e, stmt1, stmt2) =>
            s"if ${e.prettyPrint(i)} then\n${stmt1.prettyPrint(i + 1)}\n${("\t" * i)}else\n${stmt2
                .prettyPrint(i + 1)}\n${("\t" * i)}fi"
          case While(e, stmt) =>
            s"while ${e.prettyPrint(i)} do\n${stmt.prettyPrint(i + 1)}\n${("\t" * i)}done"
          case Continue(_)     => "perpetuate"
          case FuncContinue(_) => "funcContinue"
          case Begin(stmt)     => s"begin ${stmt.prettyPrint(i + 1)} end"
        })
    }

    /** Represents a skip statement in the AST.
      */
    case object Skip extends Stmt[Nothing]

    /** Represents a variable declaration in the AST.
      * @param t
      *   The type of the variable.
      * @param ident
      *   The identifier of the variable.
      * @param rvalue
      *   The initial value of the variable.
      * @param pos
      *   The position of the declaration.
      */
    case class Declare(t: Type, ident: Ident, rvalue: Expr)(
        override val pos: Pos
    ) extends Stmt[Nothing]

    /** Represents an assignment in the AST.
      * @param l
      *   The left-hand side of the assignment.
      * @param r
      *   The right-hand side of the assignment.
      * @param pos
      *   The position of the assignment.
      */
    case class Asgn(l: Expr, r: Expr)(override val pos: Pos)
        extends Stmt[Nothing]

    /** Represents a read statement in the AST.
      * @param l
      *   The expression to read into.
      * @param pos
      *   The position of the read statement.
      */
    case class Read(l: Expr)(override val pos: Pos) extends Stmt[Nothing] {
      // The type of the l-value being read into (must be TInt or TChar)
      var t: Type = TUnknown() // Will be changed during typechecking
    }

    /** Represents a free statement in the AST.
      * @param e
      *   The expression to free.
      * @param pos
      *   The position of the free statement.
      */
    case class Free(e: Expr)(override val pos: Pos) extends Stmt[Nothing]

    /** Represents a return statement in the AST.
      * @param e
      *   The expression to return.
      * @param pos
      *   The position of the return statement.
      */
    case class Return(e: Expr)(override val pos: Pos) extends Stmt[Nothing]

    /** Represents an exit statement in the AST.
      * @param e
      *   The expression to exit with.
      * @param pos
      *   The position of the exit statement.
      */
    case class Exit(e: Expr)(override val pos: Pos) extends Stmt[Nothing]

    /** Represents a print statement in the AST.
      * @param e
      *   The expression to print.
      * @param pos
      *   The position of the print statement.
      */
    case class Print(e: Expr)(override val pos: Pos) extends Stmt[Nothing] {
      // The type of the expression being printed
      var t: Type = TUnknown() // Will be changed during typechecking
    }

    /** Represents a println statement in the AST.
      * @param e
      *   The expression to print.
      * @param pos
      *   The position of the println statement.
      */
    case class Println(e: Expr)(override val pos: Pos) extends Stmt[Nothing] {
      // The type of the expression being printed
      var t: Type = TUnknown() // Will be changed during typechecking
    }

    /** Represents an if statement in the AST.
      * @param e
      *   The condition expression.
      * @param stmt1
      *   The then branch.
      * @param stmt2
      *   The else branch.
      * @param pos
      *   The position of the if statement.
      */
    case class If[T <: SymbolTableable](e: Expr, stmt1: T, stmt2: T)(
        override val pos: Pos
    ) extends Stmt[T]

    /** Represents a while statement in the AST.
      * @param e
      *   The condition expression.
      * @param stmt
      *   The body of the while loop.
      * @param pos
      *   The position of the while statement.
      */
    case class While[T <: SymbolTableable](e: Expr, stmt: T)(
        override val pos: Pos
    ) extends Stmt[T]

    /** Represents a continue statement in the AST.
      */
    case class Continue(override val pos: Pos) extends Stmt[Nothing]

    /** Similar to how continue behaves for loops, this is a continue for
      * functions.
      */
    case class FuncContinue(override val pos: Pos) extends Stmt[Nothing]

    /** Represents a begin statement in the AST.
      * @param stmt
      *   The body of the begin statement.
      * @param pos
      *   The position of the begin statement.
      */
    case class Begin[T <: SymbolTableable](stmt: T)(override val pos: Pos)
        extends Stmt[T] {

      /** A field to say whether this Begin statement was inserted by the symbol
        * tabler, for which symbol.
        */
      var redefiner: Option[Ident] = None
    }

    object Declare extends ParserBridgePos3[Type, Ident, Expr, Stmt[Raw]]
    object Asgn extends ParserBridgePos2[Expr, Expr, Stmt[Raw]]
    object Read extends ParserBridgePos1[Expr, Stmt[Raw]]
    object Free extends ParserBridgePos1[Expr, Stmt[Raw]]
    object Return extends ParserBridgePos1[Expr, Stmt[Raw]]
    object Exit extends ParserBridgePos1[Expr, Stmt[Raw]]
    object Print extends ParserBridgePos1[Expr, Stmt[Raw]]
    object Println extends ParserBridgePos1[Expr, Stmt[Raw]]
    object If extends ParserBridgePos3[Expr, Raw, Raw, Stmt[Raw]] {
      def apply(x1: Expr, x2: Raw, x3: Raw)(pos: Pos): Stmt[Raw] =
        If[Raw](x1, x2, x3)(pos)
    }
    object While extends ParserBridgePos2[Expr, Raw, Stmt[Raw]] {
      def apply(x1: Expr, x2: Raw)(pos: Pos): Stmt[Raw] =
        While[Raw](x1, x2)(pos)
    }
    object Continue extends ParserBridgePos0[Stmt[Raw]]
    object FuncContinue extends ParserBridgePos0[Stmt[Raw]]
    object Begin extends ParserBridgePos1[Raw, Stmt[Raw]] {
      def apply(x1: Raw)(pos: Pos): Stmt[Raw] = Begin[Raw](x1)(pos)
    }
  }

  /** Type alias for the parse tree.
    */
  type ParseTree = Program[Raw]

  /** Type alias for the abstract syntax tree (AST).
    */
  type AST = Program[SymbolTabled]
}
