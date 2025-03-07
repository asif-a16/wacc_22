package test.wacc.integration

import test.wacc.TestParser

import parsley.{Success, Failure}
import test.wacc.util.IgnorerFlatSpec

/** Integration tests for syntax analysis.
  */
class SyntaxIntegrationTests extends IntegrationTests("syntax")

/** Integration tests for semantic analysis.
  */
class SemanticIntegrationTests extends IntegrationTests("semantic")

/** Integration tests for code generation.
  */
class CodegenIntegrationTests extends IntegrationTests("codegen")

/** Base class for integration tests.
  * @param name
  *   The name of the test suite.
  */
abstract class IntegrationTests(private val name: String)
    extends IgnorerFlatSpec {

  TestParser.foreach(name) { (scope, test, ignored) =>
    val pendingTests: Set[String] = Set(
      "valid/runtimeErr/nullDereference/setNull2.wacc",
      "valid/runtimeErr/nullDereference/useNull1.wacc",
      "valid/runtimeErr/nullDereference/setNull1.wacc",
      "valid/runtimeErr/nullDereference/freeNull.wacc",
      "valid/runtimeErr/nullDereference/useNull2.wacc",
      "valid/runtimeErr/nullDereference/readNull1.wacc",
      "valid/runtimeErr/nullDereference/readNull2.wacc",
      "valid/runtimeErr/arrayOutOfBounds/arrayOutOfBoundsWrite.wacc",
      "valid/runtimeErr/arrayOutOfBounds/arrayOutOfBounds.wacc",
      "valid/runtimeErr/arrayOutOfBounds/arrayNegBounds.wacc",
      "valid/pairs/null.wacc",
      "valid/pairs/checkRefPair.wacc",
      "valid/pairs/readPair.wacc",
      "valid/pairs/createPair02.wacc",
      "valid/pairs/createRefPair.wacc",
      "valid/pairs/printPair.wacc",
      "valid/pairs/printNull.wacc",
      "valid/pairs/createPair.wacc",
      "valid/pairs/createPair03.wacc",
      "valid/pairs/nestedPairLeftAssign.wacc",
      "valid/pairs/nestedPairRightExtract.wacc",
      "valid/pairs/nestedPair.wacc",
      "valid/pairs/printNullPair.wacc",
      "valid/pairs/pairarray.wacc",
      "valid/pairs/free.wacc",
      "valid/pairs/writeSnd.wacc",
      "valid/pairs/linkedList.wacc",
      "valid/pairs/pairExchangeArrayOk.wacc",
      "valid/pairs/printPairOfNulls.wacc",
      "valid/pairs/writeFst.wacc",
      "valid/IO/print/printCharAsString.wacc",
      "valid/IO/print/printCharArray.wacc",
      "valid/scope/printAllTypes.wacc",
      "valid/array/arrayBasic.wacc",
      "valid/array/arrayOnHeap.wacc",
      "valid/array/arrayIndexMayBeArrayIndex.wacc",
      "valid/array/emptyArrayScope.wacc",
      "valid/array/stringFromArray.wacc",
      "valid/array/arrayEmpty.wacc",
      "valid/array/emptyArrayReplace.wacc",
      "valid/array/arrayLength.wacc",
      "valid/array/emptyArrayPrint.wacc",
      "valid/array/charArrayInStringArray.wacc",
      "valid/array/arrayLookup.wacc",
      "valid/array/emptyArrayAloneIsFine.wacc",
      "valid/array/free.wacc",
      "valid/array/modifyString.wacc",
      "valid/array/array.wacc",
      "valid/array/arrayPrint.wacc",
      "valid/array/arraySimple.wacc",
      "valid/array/emptyArrayNextLine.wacc",
      "valid/array/printRef.wacc",
      "valid/array/arrayNested.wacc",
      "valid/array/lenArrayIndex.wacc",
      "valid/advanced/hashTable.wacc",
      "valid/advanced/ticTacToe.wacc",
      "valid/advanced/binarySortTree.wacc",
      "valid/function/nested_functions/fixedPointRealArithmetic.wacc",
      "valid/function/nested_functions/mutualRecursion.wacc",
      "valid/function/nested_functions/printTriangle.wacc",
      "valid/function/nested_functions/fibonacciFullRec.wacc",
      "valid/function/nested_functions/fibonacciRecursive.wacc",
      "valid/function/nested_functions/simpleRecursion.wacc",
      "valid/function/nested_functions/printInputTriangle.wacc",
      "valid/function/simple_functions/sameArgName.wacc",
      "valid/function/simple_functions/usesArgumentWhilstMakingArgument.wacc",
      "valid/function/simple_functions/manyArgumentsInt.wacc",
      "valid/function/simple_functions/negFunction.wacc",
      "valid/function/simple_functions/functionSimpleLoop.wacc",
      "valid/function/simple_functions/sameArgName2.wacc",
      "valid/function/simple_functions/functionUpdateParameter.wacc",
      "valid/function/simple_functions/asciiTable.wacc",
      "valid/function/simple_functions/functionManyArguments.wacc",
      "valid/function/simple_functions/punning.wacc",
      "valid/function/simple_functions/functionReturnPair.wacc",
      "valid/function/simple_functions/manyArgumentsChar.wacc",
      "valid/function/simple_functions/incFunction.wacc",
    )

    itOrIgnore(
      ignored,
      s"${scope.should} for ${test}", {
        assume(!ignored, "Test is ignored")

        if (pendingTests.contains(test)) {
          pending
        }

        (wacc.compile(s"test_integration/$test", Int.MaxValue) match {
          case Success(x) => 0
          case Failure(x) =>
            if (scope.expected == 0)
              println(x.map(_.asStr).mkString("\n\n"))
            x(0).code
        }) shouldEqual scope.expected
      }
    )
  }
}
