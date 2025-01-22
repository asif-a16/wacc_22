package wacc
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers.*

import parsley.{Parsley, Result, Success}

import Expr.*

class basicTest extends AnyFlatSpec {

    "program" should "be emtpy" in {
        parser.parse("") shouldBe Success(Program(List.empty[Func], List.empty[Stmt]))
        parser.parse("yo") shouldBe Success(Program(List.empty[Func], List.empty[Stmt]))
    }
}