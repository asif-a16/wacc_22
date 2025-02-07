// package wacc.frontend.unit.generator

// import org.scalacheck.Gen

// import wacc.frontend.parser.pt.{Func, Param, Program, Stmt}
// import wacc.frontend.parser.pt.Type.*

// object ProgramGen {

//   def paramGen: Gen[Param] = for {
//     t <- Gen.oneOf(TInt, TBool, TChar, TString)
//     ident <- Gen.stringOfN(5, Gen.alphaChar)
//   } yield Param(t, ident)

//   def funcGen(stmtGen: Gen[Stmt], width: Int): Gen[Func] = for {
//     t <- Gen.oneOf(TInt, TBool, TChar, TString)
//     ident <- Gen.stringOfN(5, Gen.alphaChar)
//     params <- Gen.listOfN(width, paramGen)
//     stmts <- Gen.listOfN(width, stmtGen)
//   } yield Func(t, ident, params, stmts)

//   def programGen(stmtGen: Gen[Stmt], width: Int): Gen[Program] = for {
//     funcs <- Gen.listOfN(width, funcGen(stmtGen, width))
//     stmts <- Gen.listOfN(width, stmtGen)
//   } yield Program(funcs, stmts)

//   def sample(depth: Int, width: Int): Option[Program] = programGen(StmtGen.stmtGen(ExprGen.exprGen(depth, width), depth, width), width).sample
// }
