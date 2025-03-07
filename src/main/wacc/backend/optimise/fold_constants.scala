package wacc.backend.optimise

import wacc.frontend.ast.AST
import parsley.{Success, Result}
import wacc.error.WaccError

object Constants {
    def fold(ast: AST): Result[List[WaccError], AST] = Success(ast)
}