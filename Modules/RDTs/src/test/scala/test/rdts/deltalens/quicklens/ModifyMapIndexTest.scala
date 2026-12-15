package test.rdts.deltalens.quicklens

import test.rdts.deltalens.quicklens.TestData.*
import rdts.syntax.deltalens.*

class ModifyMapIndexTest extends munit.FunSuite {

  test("modify a non-nested map with case class item") {
    assertEquals(deltaModify(m1)(_.index("K1").a5.name).using(duplicate), m1dup)
  }

  test("modify a non-nested sorted map with case class item") {
    assertEquals(deltaModify(ms1)(_.index("K1").a5.name).using(duplicate), m1dup)
  }

  test("modify a non-nested hash map with case class item") {
    assertEquals(deltaModify(mh1)(_.index("K1").a5.name).using(duplicate), m1dup)
  }

  test("modify a non-nested listed map with case class item") {
    assertEquals(deltaModify(ml1)(_.index("K1").a5.name).using(duplicate), m1dup)
  }

  test("modify a nested map using index") {
    assertEquals(deltaModify(m2)(_.m3.index("K1").a5.name).using(duplicate), m2dup)
  }

  test("not modify if there's no such element") {
    assertEquals(deltaModify(m1)(_.index("K0").a5.name).using(duplicate), m1)
  }
}
