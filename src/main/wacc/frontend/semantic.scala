package wacc.frontend

import wacc.frontend.ast.AST
import parsley.Result
import wacc.error.WaccError.SemanticError

def semantic(ast: AST): Result[List[SemanticError], AST] = ???