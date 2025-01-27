package wacc.frontend.typechecker

// TODO: How do we produce a 1:1 mapping of ASTs to WACC programs?
// i.e. every possible AST has a corresponding, syntactically and semnatically valid, WACC program.
// I have no idea how to do this :(
object ast {
    sealed trait AST

    // Program

    // case class Program(funcs: List[Func], stat: List[Stmt]) extends AST
    // case class Func(t: Type, ident: String, params: List[Param], stmts: ReturningStmts) extends AST
    case class Param(t: Type, ident: String) extends AST

    // Expr
    sealed trait Expr extends AST
    sealed trait ENum extends Expr
    sealed trait EBool extends Expr
    sealed trait EChar extends Expr
    sealed trait EArr extends Expr
    sealed trait EStr extends EArr

    case class Not(e: EBool) extends EBool
    case class Neg(e: ENum) extends ENum
    case class Len(e: EArr) extends ENum
    case class Ord(e: EChar) extends ENum
    case class Chr(e: ENum) extends EChar
    case class Mul(e1: ENum, e2: ENum) extends ENum
    case class Div(e1: ENum, e2: ENum) extends ENum
    case class Mod(e1: ENum, e2: ENum) extends ENum
    case class Add(e1: ENum, e2: ENum) extends ENum
    case class Sub(e1: ENum, e2: ENum) extends ENum
    case class Greater(e1: ENum, e2: ENum) extends EBool
    case class GreaterEq(e1: ENum, e2: ENum) extends EBool
    case class Less(e1: ENum, e2: ENum) extends EBool
    case class LessEq(e1: ENum, e2: ENum) extends EBool
    case class Eq(e1: Expr, e2: Expr) extends EBool
    case class Neq(e1: Expr, e2: Expr) extends EBool
    case class And(e1: EBool, e2: EBool) extends EBool
    case class Or(e1: EBool, e2: EBool) extends EBool

    case class IntLiteral(i: Int) extends ENum
    case class BoolLiteral(b: Boolean) extends EBool
    case class CharLiteral(c: Char) extends EChar
    case class StrLiteral(s: String) extends EStr
    // case class Identifier(ident: String) extends Expr

    // Types

    sealed trait Type extends AST
    sealed trait Arrayable extends Type
    sealed trait Pairable extends Type

    case object TInt extends Arrayable with Pairable
    case object TBool extends Arrayable with Pairable
    case object TChar extends Arrayable with Pairable
    case object TString extends Arrayable with Pairable
    case object TErasedPair extends Pairable

    case class TPair(fst: Type, snd: Type) extends Arrayable
    // TODO: Can we keep the length here?
    case class TArray(length: Int, t: Arrayable) extends Pairable

}