package test.wacc.golden

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.golden.GoldenMatchers
import org.scalatest.matchers.should.Matchers._

class ParserGoldenTests extends AnyFlatSpec with GoldenMatchers {
    "golden tests" should "register" in {
        """Hello world,
          |This is a file!
          |
          |It spans many lines.
          |""".stripMargin should matchGolden("test_golden/helloworld.golden")
    }
}