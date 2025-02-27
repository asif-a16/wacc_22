package test.wacc.util

import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec

class IgnorerFlatSpec extends AnyFlatSpec with Matchers {
  def itOrIgnore(ignored: Boolean, succeed: String, testBody: => Unit): Unit = {
    if (ignored)
      ignore should succeed in testBody
    else
      it should succeed in testBody
  }
}
