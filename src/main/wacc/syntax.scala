package wacc
// declaration follows the same order as displayed in the WACCLangSpec.pdf
// comments are left out bc we're meant to ignore it anyways
// some of the types could be more specific, but shouldnt be necessary?

import parsley.generic

enum Expr {
    case Not(e: Expr)                // !
    case Negation(e: Expr)           // unary minus
    case Len(e: Expr)
    case Ord(e: Expr)
    case Chr(e: Expr)
    case Mul(x: Expr, y: Expr)
    case Div(x: Expr, y: Expr)
    case Mod(x: Expr, y: Expr)
    case Add(x: Expr, y: Expr)
    case Min(x: Expr, y: Expr)       // binary minus
    case Greater(x: Expr, y: Expr)   // >
    case GreaterEq(x: Expr, y: Expr) // >=
    case Less(x: Expr, y: Expr)      // <
    case LessEq(x: Expr, y: Expr)    // <=
    case Eq(x: Expr, y: Expr)        // ==
    case NEq(x: Expr, y: Expr)       // !=
    case And(x: Expr, y: Expr)       // &&
    case Or(x: Expr, y: Expr)        // ||
    
    // atom
    case Val(x: BigInt)
    case TBool
    case FBool
    case Char(c: Char)       // parse '' in parser. need to recognise illegal characrers too
    case Str(v: String)     // parse "" in parser
    case Null               // pair-liter is just null
    case Ident(v: String)
    case ArrayElem(i: Ident, es: List[Expr]) // parse [] properly, must be parsed [][][][] also >= 1
    case Brackets           // deal with this case () in the parser code

    // lvalue
    // case Ident already defined
    case ArrayElemAsgn(ident: Ident, ArrayElem: Expr)
    // pair-elem
    case Fst(e: Expr)
    case Snd(e: Expr)
    
    // rvalue
    case ArrayLiter(es: List[Expr])    // may be otehr ways to implement this
    case NewPair(fst: Expr, snd: Expr) //
    // case PairElem done already as Fst and Snd
    case Call(ident: Ident, args: List[Expr])
}

enum Type { // would Naming be an issue?
    // base type
    case Int
    case Bool
    case Char
    case String

    // array type
    case Array(t: Type)

    // pair-type
    case Pair(fst: Type, snd: Type)
    case Erased
}


case class Program(funcs: List[Func], statement: List[Stmt])
object Program extends generic.ParserBridge2[List[Func],List[Stmt],Program]
case class Func(t: Type, ident: Expr.Ident, params: List[Param], stmt: List[Stmt])
case class Param(t: Type, ident: Expr.Ident)

enum Stmt {
    case Skip
    case Declare(t: Type, ident: Expr.Ident, rvalue: Expr)
    case Asgn(l: Expr, r: Expr)
    case Read(l: Expr)
    case Free(e: Expr)
    case Return(e: Expr)
    case Exit(e: Expr)
    case Print(e: Expr)
    case Println(e: Expr)
    case If(e: Expr, stmt1: Stmt, stmt2: Stmt)
    case While(e: Expr, stmt: Stmt)
    case Begin(stmt: Stmt)
    // case Semicolon() 
    // parse semicolon in the parser, show as a list
}
