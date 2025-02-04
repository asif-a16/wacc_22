package wacc.frontend

import wacc.frontend.ast.AST
import parsley.{Result, Success, Failure}
import wacc.error.WaccError.SemanticError
import wacc.frontend.ast.{Stmt, Scoped, Expr, Scope, Type}
import scala.collection.mutable
import scala.util.control.Breaks._

case class TypedAst(stmts: List[TypedStmt])

case class TypedStmt(stmt: Stmt[Scoped], ty: SemType) {
  def getType: SemType = ty
}

type BinOp = Expr.Mul | Expr.Div | Expr.Mod | Expr.Add | Expr.Sub |
             Expr.Greater | Expr.GreaterEq | Expr.Less | Expr.LessEq |
             Expr.Eq | Expr.Neq | Expr.And | Expr.Or

class TypecheckContext {
  val errors: mutable.Builder[SemanticError, List[SemanticError]] = List.newBuilder
  private var currentScope: Scope = Map()
  private var functions: List[ast.Func[Scoped]] = List()
  
  def setScope(scope: Scope): Unit = {
    currentScope = scope
  }
  
  def getScope: Scope = currentScope
  def done(): List[SemanticError] = errors.result()
  
  def setFunctions(funcs: List[ast.Func[Scoped]]): Unit = {
    functions = funcs
  }
  
  def getFunctions: List[ast.Func[Scoped]] = functions
} 

def semantic(ast: AST): Result[List[SemanticError], TypedAst] = {
  implicit val ctx = new TypecheckContext()
  val typedStmts = ast.stmts.stmts.map(stmt => {
    val ty = checkStmt(stmt)
    new TypedStmt(stmt, ty)
  })
  val newAst = new TypedAst(typedStmts)
  val errors = ctx.done()
  return if (errors.isEmpty) Success(newAst) else Failure(errors)
}

type SemType = ast.Type | UnknownType.type
object UnknownType
val ? = UnknownType

def checkStmt(stmt: Stmt[Scoped])(implicit ctx: TypecheckContext): SemType = stmt match {
  case Stmt.Skip => 
    Type.TUnit
  
  case Stmt.Declare(t, ident, rvalue) => {
    val rtype = check(rvalue)
    if (t != rtype && rtype != ?) {
      ctx.errors += SemanticError(rvalue.pos, None, s"Type mismatch in declaration: expected $t but got $rtype")
    }
    t
  }
  
  case Stmt.Asgn(lhs, rhs) => {
    val ltype = check(lhs)
    val rtype = check(rhs)
    if (ltype != rtype && ltype != ? && rtype != ?) {
      ctx.errors += SemanticError(rhs.pos, None, s"Type mismatch in assignment: $ltype and $rtype")
    }
    ltype
  }
  
  case Stmt.Read(variable) => {
    val vtype = check(variable)
    if (vtype != Type.TInt && vtype != Type.TChar && vtype != ?) {
      ctx.errors += SemanticError(variable.pos, None, "Can only read into int or char variables")
    }
    vtype
  }
  
  case Stmt.Free(expr) => {
    val etype = check(expr)
    etype match {
      case Type.TArray(_) | Type.TPair(_, _) => ()
      case ? => ()
      case _ => ctx.errors += SemanticError(expr.pos, None, "Can only free arrays and pairs")
    }
    Type.TUnit
  }
  
  case Stmt.Return(expr) => 
    check(expr)
  
  case Stmt.Exit(expr) => {
    val etype = check(expr)
    if (etype != Type.TInt && etype != ?) {
      ctx.errors += SemanticError(expr.pos, None, "Exit code must be an integer")
    }
    Type.TUnit
  }
  
  case Stmt.Print(expr) =>
    check(expr) // All types are printable
    Type.TUnit

  case Stmt.Println(expr) =>
    check(expr) // All types are printable
    Type.TUnit
  
  case Stmt.If(cond, thenStmt, elseStmt) => {
    val condType = check(cond)
    if (condType != Type.TBool && condType != ?) {
      ctx.errors += SemanticError(cond.pos, None, "Condition must be boolean")
    }
    // Check both branches return same type
    val thenType = checkStmt(thenStmt.asInstanceOf[Stmt[Scoped]])
    val elseType = checkStmt(elseStmt.asInstanceOf[Stmt[Scoped]])
    if (thenType != elseType) {
      ctx.errors += SemanticError(cond.pos, None, "Branch types must match")
    }
    thenType
  }
  
  case Stmt.While(cond, body) => {
    val condType = check(cond)
    if (condType != Type.TBool && condType != ?) {
      ctx.errors += SemanticError(cond.pos, None, "Condition must be boolean")
    }
    checkStmt(body.asInstanceOf[Stmt[Scoped]])
    Type.TUnit
  }
  
  case Stmt.Begin(body) => 
    checkStmt(body.asInstanceOf[Stmt[Scoped]])
}

def check(lhs: Expr, rhs: Expr)(implicit ctx: TypecheckContext): SemType = {
  val lhsType = check(lhs)
  val rhsType = check(rhs)
  if (lhsType != rhsType) {
    ctx.errors += SemanticError(rhs.pos, None, "Type mismatch")
    return ?
  }
  return lhsType
}

def check(expr: Expr)(implicit ctx: TypecheckContext): SemType = expr match {
  case expr: Expr.Not => {
    val t = check(expr.e)
    if (t != Type.TBool && t != ?) {
      ctx.errors += SemanticError(expr.pos, None, "Type mismatch")
    }
    Type.TBool
  }
  case expr: Expr.Neg => {
    val t = check(expr.e)
    if (t != Type.TInt && t != ?) {
      ctx.errors += SemanticError(expr.pos, None, "Type mismatch")
    }
    Type.TInt
  }
  case expr: Expr.Len => {
    val t = check(expr.e)
    t match {
      case Type.TArray(_) => Type.TInt
      case _ if t != ? => {
        ctx.errors += SemanticError(expr.pos, None, "Type mismatch")
        Type.TInt
      }
      case _ => Type.TInt
    }
  }
  case expr: Expr.Ord => {
    val t = check(expr.e)
    if (t != Type.TChar && t != ?) {
      ctx.errors += SemanticError(expr.pos, None, "Type mismatch")
    }
    Type.TInt
  }
  case expr: Expr.Chr => {
    val t = check(expr.e)
    if (t != Type.TInt && t != ?) {
      ctx.errors += SemanticError(expr.pos, None, "Type mismatch")
    }
    Type.TChar
  }
  case expr: BinOp => checkBinOp(expr)
  case _: Expr.IntLiteral => Type.TInt
  case _: Expr.BoolLiteral => Type.TBool
  case _: Expr.CharLiteral => Type.TChar
  case _: Expr.StrLiteral => Type.TString
  case _: Expr.PairLiteral => Type.TErasedPair
  case expr: Expr.Identifier => getTypeOfIdentifier(expr.ident)
  case expr: Expr.ArrayElem => getTypeOfArrayElements(expr.es)
  case expr: Expr.Fst => {
    val t = check(expr.e)
    t match {
      case Type.TPair(fst, _) => fst
      case _ => {
        ctx.errors += SemanticError(expr.pos, None, "Type mismatch")
        ?
      }
    }
  }
  case expr: Expr.Snd => {
    val t = check(expr.e)
    t match {
      case Type.TPair(_, snd) => snd
      case _ => {
        ctx.errors += SemanticError(expr.pos, None, "Type mismatch")
        ?
      }
    }
  }
  case expr: Expr.ArrayLiter => {
    val elemType = getTypeOfArrayElements(expr.es)
    Type.TArray(elemType.asInstanceOf[Type])
  }
  case expr: Expr.NewPair => {
    val fstType = check(expr.fst)
    val sndType = check(expr.snd)
    Type.TPair(fstType.asInstanceOf[Type], sndType.asInstanceOf[Type])
  }
  case expr: Expr.Call => getReturnTypeOfFunctionCall(expr.ident, expr.args)
}

// Update parameter type in checkBinOp
private def checkBinOp(expr: BinOp)(implicit ctx: TypecheckContext): SemType = {
  // Extract x and y based on specific case
  val (x, y) = expr match {
    case Expr.Mul(x, y,_) => (x, y)
    case Expr.Div(x, y,_) => (x, y)
    case Expr.Mod(x, y,_) => (x, y)
    case Expr.Add(x, y,_) => (x, y)
    case Expr.Sub(x, y,_) => (x, y)
    case Expr.Greater(x, y,_) => (x, y)
    case Expr.GreaterEq(x, y,_) => (x, y)
    case Expr.Less(x, y,_) => (x, y)
    case Expr.LessEq(x, y,_) => (x, y)
    case Expr.Eq(x, y,_) => (x, y)
    case Expr.Neq(x, y,_) => (x, y)
    case Expr.And(x, y,_) => (x, y)
    case Expr.Or(x, y,_) => (x, y)
  }
  
  val xType = check(x)
  val yType = check(y)
  
  expr match {
    case _: (Expr.Mul | Expr.Div | Expr.Mod | Expr.Add | Expr.Sub) => {
      if (xType != Type.TInt || yType != Type.TInt) {
        if (xType != ? && yType != ?) {
          ctx.errors += SemanticError(expr.pos, None, "Type mismatch")
        }
      }
      Type.TInt
    }
    case _: (Expr.Greater | Expr.GreaterEq | Expr.Less | Expr.LessEq) => {
      if (xType != Type.TInt || yType != Type.TInt) {
        if (xType != ? && yType != ?) {
          ctx.errors += SemanticError(expr.pos, None, "Type mismatch")
        }
      }
      Type.TBool
    }
    case _: (Expr.Eq | Expr.Neq) => {
      if (xType != yType && xType != ? && yType != ?) {
        ctx.errors += SemanticError(expr.pos, None, "Type mismatch")
      }
      Type.TBool
    }
    case _: (Expr.And | Expr.Or) => {
      if (xType != Type.TBool || yType != Type.TBool) {
        if (xType != ? && yType != ?) {
          ctx.errors += SemanticError(expr.pos, None, "Type mismatch")
        }
      }
      Type.TBool
    }
  }

}

private def getTypeOfArrayElements(es: List[Expr])(implicit ctx: TypecheckContext): SemType = {
  if (es.isEmpty) return ?
  
  val firstType = check(es.head)
  var resultType = firstType
  breakable {
    for (elem <- es.tail) {
      val elemType = check(elem)
      if (elemType != firstType && elemType != ? && firstType != ?) {
        ctx.errors += SemanticError(elem.pos, None, "Array elements must have the same type")
        resultType = ?
        break
      }
    }
  }
  resultType
}

private def isPairType(t: SemType): Boolean = t match {
  case Type.TPair(_, _) => true
  case Type.TArray(elemType) => isPairType(elemType)
  case _ => false
}
private def getTypeOfIdentifier(ident: String)(implicit ctx: TypecheckContext): SemType = {
  // Get the current scope and look up the identifier
  val symbol = ctx.getScope(ident)
  symbol.ty
}

private def getReturnTypeOfFunctionCall(
    ident: String, 
    args: List[Expr]
)(implicit ctx: TypecheckContext): SemType = {
  // Find the first expression to get its position for error reporting
  val callPos = args.headOption.map(_.pos).getOrElse((0,0))
  
  val functionOpt = ctx.getFunctions.find(_.ident == ident)
  
  functionOpt match {
    case None => 
      ctx.errors += SemanticError(callPos, None, s"Function $ident not found")
      ?
    case Some(func) => {
      if (args.length != func.params.length) {
        ctx.errors += SemanticError(
          callPos, 
          None, 
          s"Function $ident expects ${func.params.length} arguments but got ${args.length}"
        )
        return ?
      }
      
      for ((arg, param) <- args.zip(func.params)) {
        val argType = check(arg)
        if (argType != param.t && argType != ?) {
          ctx.errors += SemanticError(
            arg.pos,
            None,
            s"Type mismatch in function call: expected ${param.t} but got $argType"
          )
        }
      }
      
      func.t
    }
  }
}