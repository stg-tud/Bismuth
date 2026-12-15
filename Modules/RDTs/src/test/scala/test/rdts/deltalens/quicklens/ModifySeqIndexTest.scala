package test.rdts.deltalens.quicklens

import test.rdts.deltalens.quicklens.TestData.*
import rdts.syntax.deltalens.*

class ModifySeqIndexTest extends munit.FunSuite {

  test("modify a non-nested seq with case class item") {
    assertEquals(deltaModify(s1)(_.index(2).a4.a5.name).using(duplicate), l1at2dup)
    assertEquals(
      deltaModify(s1)(_.index(2))
        .using(a3 => deltaModify(a3)(_.a4.a5.name).using(duplicate)),
      l1at2dup
    )
  }

  test("modify a nested seq using index") {
    assertEquals(deltaModify(ss1)(_.index(2).index(1).name).using(duplicate), ll1at2at1dup)
  }

  test("modify a nested seq using index and each") {
    assertEquals(deltaModify(ss1)(_.index(2).each.name).using(duplicate), ll1at2eachdup)
    assertEquals(deltaModify(ss1)(_.each.index(1).name).using(duplicate), ll1eachat1dup)
  }

  test("produce an empty sequence if given index does not exist") {
    assertEquals(deltaModify(s1)(_.index(10).a4.a5.name).using(duplicate), Nil)
  }
}
