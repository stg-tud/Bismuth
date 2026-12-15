package test.rdts.deltalens.quicklens

import test.rdts.deltalens.quicklens.TestData.*
import rdts.syntax.deltalens.*

class ModifyArrayIndexTest extends munit.FunSuite {

  test("modify a non-nested array with case class item") {
    assert(deepEquals(deltaModify(ar1)(_.index(2).a4.a5.name).using(duplicate), l1at2dup))
    assert(deepEquals(
      deltaModify(ar1)(_.index(2))
        .using(a3 => deltaModify(a3)(_.a4.a5.name).using(duplicate)),
      l1at2dup
    ))
  }

  test("modify a nested array using index") {
    assert(deepEquals(deltaModify(arar1)(_.index(2).index(1).name).using(duplicate), ll1at2at1dup))
  }

  test("modify a nested array using index and each") {
    assert(deepEquals(deltaModify(arar1)(_.index(2).each.name).using(duplicate), ll1at2eachdup))
    assert(deepEquals(deltaModify(arar1)(_.each.index(1).name).using(duplicate), ll1eachat1dup))
  }

  test("produce an empty array if given index does not exist") {
    assert(deepEquals(deltaModify(ar1)(_.index(10).a4.a5.name).using(duplicate), Nil))
  }
}
