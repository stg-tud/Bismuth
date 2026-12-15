package test.rdts.deltalens.quicklens

import test.rdts.deltalens.quicklens.TestData.*
import rdts.syntax.deltalens.*

class ModifyLazyTest extends munit.FunSuite {
  test("modify a single-nested case class field") {
    val ml = modifyLens[A5](_.name).using(duplicate)
    assertEquals(ml(a5), a5dup)
  }

  test("modify a deeply-nested case class field") {
    val ml = modifyLens[A1](_.a2.a3.a4.a5.name).using(duplicate)
    assertEquals(ml(a1), a1dup)
  }

  test("modify several fields") {
    val ml = modifyAllLens[B1](_.b2, _.b3.each).using(duplicate)
    assertEquals(ml(b1), b1dupdup)
  }

  test("modify a case class field if the condition is true") {
    val ml = modifyLens[A5](_.name).usingIf(true)(duplicate)
    assertEquals(ml(a5), a5dup)
  }

  test("produce bottom if the condition is false") {
    val ml = modifyLens[A5](_.name).usingIf(false)(duplicate)
    assertEquals(ml(a5), A5(""))
  }

  test("produce bottom if the value is not defined") {
    assertEquals(modifyLens[A5](_.name).setToIfDefined(None)(a5), A5(""))
    assertEquals(modifyLens[A5](_.name).setToIf(false)("mod")(a5), A5(""))
  }
}
