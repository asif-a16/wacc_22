package wacc
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers.*
import wacc.frontend.unit.generator.ProgramGen

class basicTest extends AnyFlatSpec {

    "program" should "work" in {
        ProgramGen.sample(2,2) should matchPattern {
            case Some(_) =>
        }
    }
}
