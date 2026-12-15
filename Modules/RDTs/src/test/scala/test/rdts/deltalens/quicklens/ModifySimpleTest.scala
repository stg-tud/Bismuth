package test.rdts.deltalens.quicklens

import test.rdts.deltalens.quicklens.TestData.*
import rdts.syntax.deltalens.*

class ModifySimpleTest extends munit.FunSuite {
  test("modify a single-nested case class field") {
    assertEquals(deltaModify(a5)(_.name).using(duplicate), a5dup)
  }

  test("modify a single-nested case class field using apply") {
    assertEquals(deltaModify(a5)(_.name)(duplicate), a5dup)
  }

  test("modify a deeply-nested case class field") {
    assertEquals(deltaModify(a1)(_.a2.a3.a4.a5.name).using(duplicate), a1dup)
  }

  test("modify several fields") {
    assertEquals(deltaModifyAll(b1)(_.b2, _.b3.each).using(duplicate), b1dupdup)
  }

  test("modify a case class field if the condition is true") {
    assertEquals(deltaModify(a5)(_.name).usingIf(true)(duplicate), a5dup)
  }

  test("produce bottom if the condition is false") {
    assertEquals(deltaModify(a5)(_.name).usingIf(false)(duplicate), A5(""))
  }

  test("modify polymorphic case class field") {
    assertEquals(deltaModify(aPoly)(_.poly).using(duplicate), aPolyDup)
  }

  test("modify polymorphic case class field using apply") {
    assertEquals(deltaModify(aPoly)(_.poly)(duplicate), aPolyDup)
  }

  test("modify polymorphic case class field if condition is true") {
    assertEquals(deltaModify(aPoly)(_.poly).usingIf(true)(duplicate), aPolyDup)
  }
  test("produce bottom for a polymorphic case class if condition is false") {
    assertEquals(deltaModify(aPoly)(_.poly).usingIf(false)(duplicate), APoly("", 0))
  }
}
