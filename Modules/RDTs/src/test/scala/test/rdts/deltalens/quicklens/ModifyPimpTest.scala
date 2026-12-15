package test.rdts.deltalens.quicklens

import test.rdts.deltalens.quicklens.TestData.*
import rdts.syntax.deltalens.*

class ModifyPimpTest extends munit.FunSuite {
  test("modify a field once") {
    assertEquals(a1.deltaModify(_.a2.a3.a4.a5.name).using(duplicate), a1dup)
  }

  test("modify a deeply-nested case class field") {
    assertEquals(
      a1.deltaModify(_.a2.a3.a4.a5.name)
        .using(duplicate)
        .deltaModify(_.a2.a3.a4.a5.name)
        .using(duplicate),
      a1dupdup
    )
  }

  test("modify several fields") {
    assertEquals(b1.deltaModifyAll(_.b2, _.b3.each).using(duplicate), b1dupdup)
  }

  test("modify polymorphic case class field") {
    assertEquals(aPoly.deltaModify(_.poly).using(duplicate), aPolyDup)
  }
}
