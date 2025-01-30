// package wacc.frontend.unit.generator

// import org.scalacheck.Gen

// import wacc.frontend.parser.pt.{Stmt, Expr, Type}
// import wacc.frontend.parser.pt.Stmt.*

// object StmtGen {

//   // Base generators for statements
//   val skipGen: Gen[Stmt] = Gen.const(Skip)

//   def declareGen(exprGen: Gen[Expr]): Gen[Stmt] = for {
//     t <- Gen.oneOf(Type.TInt, Type.TBool, Type.TChar, Type.TString)
//     ident <- Gen.stringOfN(5, Gen.alphaChar)
//     rvalue <- exprGen
//   } yield Declare(t, ident, rvalue)

//   def asgnGen(exprGen: Gen[Expr]): Gen[Stmt] = for {
//     l <- exprGen
//     r <- exprGen
//   } yield Asgn(l, r)

//   def ifGen(exprGen: Gen[Expr], stmtGen: Gen[Stmt], width: Int): Gen[Stmt] = for {
//     cond <- exprGen
//     thenBranch <- Gen.listOfN(width, stmtGen)
//     elseBranch <- Gen.listOfN(width, stmtGen)
//   } yield If(cond, thenBranch, elseBranch)

//   def stmtGen(exprGen: Gen[Expr], depth: Int, width: Int): Gen[Stmt] = {
//     if (depth <= 0) Gen.oneOf(skipGen, declareGen(exprGen))
//     else {
//       val subStmtGen = stmtGen(exprGen, depth - 1, width)
//       Gen.oneOf(
//         skipGen,
//         declareGen(exprGen),
//         asgnGen(exprGen),
//         ifGen(exprGen, subStmtGen, width),
//         for {
//           cond <- exprGen
//           body <- Gen.listOfN(width, subStmtGen)
//         } yield While(cond, body),
//         Gen.listOfN(width, subStmtGen).map(Begin.apply)
//       )
//     }
//   }
// }
