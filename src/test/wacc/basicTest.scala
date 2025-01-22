package wacc
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers.*

import parsley.{Result, Success}

class basicTest extends AnyFlatSpec {

    "program" should "be emtpy" in {
        parser.parse("") shouldBe Success(Program(List.empty[Func], List.empty[Stmt]))
        parser.parse("yo") shouldBe Success(Program(List.empty[Func], List.empty[Stmt]))
    }
}