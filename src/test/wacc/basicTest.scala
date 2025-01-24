package wacc
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers.*
import parsley.{Result, Success}
import wacc.frontend.syntax.Program
import wacc.frontend.syntax.Func
import wacc.frontend.syntax.Stmt

class basicTest extends AnyFlatSpec {

    "program" should "be emtpy" in {
        parser.parse("") shouldBe Success(Program(List.empty[Func], List.empty[Stmt]))
        parser.parse("yo") shouldBe Success(Program(List.empty[Func], List.empty[Stmt]))
    }
}
