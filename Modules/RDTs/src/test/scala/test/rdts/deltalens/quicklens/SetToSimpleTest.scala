package test.rdts.deltalens.quicklens

import test.rdts.deltalens.quicklens.TestData.*
import rdts.base.Bottom
import rdts.syntax.deltalens.*

class SetToSimpleTest extends munit.FunSuite {
  test("set a new value of a single-nested case class field") {
    assertEquals(deltaModify(a1)(_.a2.a3.a4.a5.name).setTo("mod"), a1mod)
  }

  test("set a new value in a case class if the condition is true") {
    assertEquals(deltaModify(a1)(_.a2.a3.a4.a5.name).setToIf(true)("mod"), a1mod)
  }

  test("produce bottom if the condition is false") {
    assertEquals(deltaModify(a1)(_.a2.a3.a4.a5.name).setToIf(false)("mod"), Bottom.empty[A1])
  }

  test("set a new value in a case class if it is defined") {
    assertEquals(deltaModify(a1)(_.a2.a3.a4.a5.name).setToIfDefined(Some("mod")), a1mod)
  }

  test("produce bottom if the value is not defined") {
    assertEquals(deltaModify(a1)(_.a2.a3.a4.a5.name).setToIfDefined(None), Bottom.empty[A1])
  }
}
