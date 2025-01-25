package wacc.frontend.syntax
// declaration follows the same order as displayed in the WACCLangSpec.pdf
// comments are left out bc we're meant to ignore it anyways
// some of the types could be more specific, but shouldnt be necessary?

import parsley.generic

enum Expr {
    case Not(e: Expr)                // !
    case Neg(e: Expr)           // unary minus
    case Len(e: Expr)
    case Ord(e: Expr)
    case Chr(e: Expr)
    case Mul(x: Expr, y: Expr)
    case Div(x: Expr, y: Expr)
    case Mod(x: Expr, y: Expr)
    case Add(x: Expr, y: Expr)
    case Sub(x: Expr, y: Expr)       // binary minus
    case Greater(x: Expr, y: Expr)   // >
    case GreaterEq(x: Expr, y: Expr) // >=
    case Less(x: Expr, y: Expr)      // <
    case LessEq(x: Expr, y: Expr)    // <=
    case Eq(x: Expr, y: Expr)        // ==
    case Neq(x: Expr, y: Expr)       // !=
    case And(x: Expr, y: Expr)       // &&
    case Or(x: Expr, y: Expr)        // ||
    
    // atom
    case IntLiteral(x: Long)
    case BoolLiteral(b: Boolean)
    case CharLiteral(c: Char)       // parse '' in parser. need to recognise illegal characrers too
    case StrLiteral(v: String)     // parse "" in parser
    case Identifier(ident: String)
    case PairLiteral               // pair-liter is just null
    case ArrayElem(i: String, es: List[Expr]) // parse [] properly, must be parsed [][][][] also >= 1
    // case Brackets           // deal with this case () in the parser code

    // lvalue
    // case Ident already defined
    case ArrayElemAsgn(ident: String, ArrayElem: Expr)
    // pair-elem
    case Fst(e: Expr)
    case Snd(e: Expr)
    
    // rvalue
    case ArrayLiter(es: List[Expr])    // may be otehr ways to implement this
    case NewPair(fst: Expr, snd: Expr) //
    // case PairElem done already as Fst and Snd
    case Call(ident: String, args: List[Expr])
}

object Expr {
    object Not extends generic.ParserBridge1[Expr,Expr]
    object Neg extends generic.ParserBridge1[Expr,Expr]
    object Len extends generic.ParserBridge1[Expr,Expr]
    object Ord extends generic.ParserBridge1[Expr,Expr]
    object Chr extends generic.ParserBridge1[Expr,Expr]
    object Mul extends generic.ParserBridge2[Expr,Expr,Expr]
    object Div extends generic.ParserBridge2[Expr,Expr,Expr]
    object Mod extends generic.ParserBridge2[Expr,Expr,Expr]
    object Add extends generic.ParserBridge2[Expr,Expr,Expr]
    object Sub extends generic.ParserBridge2[Expr,Expr,Expr]
    object Greater extends generic.ParserBridge2[Expr,Expr,Expr]
    object GreaterEq extends generic.ParserBridge2[Expr,Expr,Expr]
    object Less extends generic.ParserBridge2[Expr,Expr,Expr]
    object LessEq extends generic.ParserBridge2[Expr,Expr,Expr]
    object Eq extends generic.ParserBridge2[Expr,Expr,Expr]
    object Neq extends generic.ParserBridge2[Expr,Expr,Expr]
    object And extends generic.ParserBridge2[Expr,Expr,Expr]
    object Or extends generic.ParserBridge2[Expr,Expr,Expr]

    object IntLiteral extends generic.ParserBridge1[Long,Expr]
    object BoolLiteral extends generic.ParserBridge1[Boolean,Expr]
    object CharLiteral extends generic.ParserBridge1[Char,Expr]
    object StrLiteral extends generic.ParserBridge1[String,Expr]
    object Identifier extends generic.ParserBridge1[String,Expr]
    object ArrayElem extends generic.ParserBridge2[String,List[Expr],Expr]
    
    object ArrayElemAsgn extends generic.ParserBridge2[String,Expr,Expr]
    object Fst extends generic.ParserBridge1[Expr,Expr]
    object Snd extends generic.ParserBridge1[Expr,Expr]

    object ArrayLiter extends generic.ParserBridge1[List[Expr],Expr]
    object NewPair extends generic.ParserBridge2[Expr,Expr,Expr]
    object Call extends generic.ParserBridge2[String,List[Expr],Expr]
}


enum Type { // would Naming be an issue?
    // base type
    case TInt
    case TBool
    case TChar
    case TString

    // array type
    case TArray(t: Type)

    // pair-type
    case TPair(fst: Type, snd: Type)
    case TErasedPair
}

object Type {
    object TArray extends generic.ParserBridge1[Type,Type]
    object TPair extends generic.ParserBridge2[Type,Type,Type]
}


case class Program(funcs: List[Func], statement: List[Stmt])
object Program extends generic.ParserBridge2[List[Func],List[Stmt],Program]
case class Func(t: Type, ident: String, params: List[Param], stmt: List[Stmt])
object Func extends generic.ParserBridge4[Type,String,List[Param],List[Stmt],Func]
case class Param(t: Type, ident: String)
object Param extends generic.ParserBridge2[Type,String,Param]

enum Stmt {
    case Skip
    case Declare(t: Type, ident: String, rvalue: Expr)
    case Asgn(l: Expr, r: Expr)
    case Read(l: Expr)
    case Free(e: Expr)
    case Return(e: Expr)
    case Exit(e: Expr)
    case Print(e: Expr)
    case Println(e: Expr)
    case If(e: Expr, stmt1: List[Stmt], stmt2: List[Stmt])
    case While(e: Expr, stmt: List[Stmt])
    case Begin(stmt: List[Stmt])
    // case Semicolon() 
    // parse semicolon in the parser, show as a list
}

object Stmt {
    object Declare extends generic.ParserBridge3[Type,String,Expr,Stmt]
    object Asgn extends generic.ParserBridge2[Expr,Expr,Stmt]
    object Read extends generic.ParserBridge1[Expr,Stmt]
    object Free extends generic.ParserBridge1[Expr,Stmt]
    object Return extends generic.ParserBridge1[Expr,Stmt]
    object Exit extends generic.ParserBridge1[Expr,Stmt]
    object Print extends generic.ParserBridge1[Expr,Stmt]
    object Println extends generic.ParserBridge1[Expr,Stmt]
    object If extends generic.ParserBridge3[Expr,List[Stmt],List[Stmt],Stmt]
    object While extends generic.ParserBridge2[Expr,List[Stmt],Stmt]
    object Begin extends generic.ParserBridge1[List[Stmt],Stmt]
}