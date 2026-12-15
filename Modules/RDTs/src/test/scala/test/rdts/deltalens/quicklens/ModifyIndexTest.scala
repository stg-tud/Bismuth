package test.rdts.deltalens.quicklens

import test.rdts.deltalens.quicklens.TestData.*
import rdts.syntax.deltalens.*

class ModifyIndexTest extends munit.FunSuite {

  test("modify a non-nested list with case class item") {
    assertEquals(deltaModify(l1)(_.index(2).a4.a5.name).using(duplicate), l1at2dup)
    assertEquals(
      deltaModify(l1)(_.index(2))
        .using(a3 => deltaModify(a3)(_.a4.a5.name).using(duplicate)),
      l1at2dup
    )
  }

  test("modify a nested list using index") {
    assertEquals(deltaModify(ll1)(_.index(2).index(1).name).using(duplicate), ll1at2at1dup)
  }

  test("modify a nested list using index and each") {
    assertEquals(deltaModify(ll1)(_.index(2).each.name).using(duplicate), ll1at2eachdup)
    assertEquals(deltaModify(ll1)(_.each.index(1).name).using(duplicate), ll1eachat1dup)
  }

  test("modify both lists and options") {
    assertEquals(deltaModify(y1)(_.y2.y3.index(1).y4.each.name).using(duplicate), y1at1dup)
  }

  test("produce an empty sequence if given index does not exist") {
    assertEquals(deltaModify(l1)(_.index(10).a4.a5.name).using(duplicate), Nil)
  }
}
