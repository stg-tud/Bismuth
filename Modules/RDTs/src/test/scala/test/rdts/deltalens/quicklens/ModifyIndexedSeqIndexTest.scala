package test.rdts.deltalens.quicklens

import test.rdts.deltalens.quicklens.TestData.*
import rdts.syntax.deltalens.*

class ModifyIndexedSeqIndexTest extends munit.FunSuite {

  test("modify a non-nested indexed seq with case class item") {
    assert(deltaModify(is1)(_.index(2).a4.a5.name).using(duplicate) == l1at2dup)
    assert(deltaModify(is1)(_.index(2))
      .using(a3 => deltaModify(a3)(_.a4.a5.name).using(duplicate)) == l1at2dup)
  }

  test("modify a nested indexed seq using index") {
    assert(deltaModify(iss1)(_.index(2).index(1).name).using(duplicate) == ll1at2at1dup)
  }

  test("modify a nested indexed seq using index and each") {
    assert(deltaModify(iss1)(_.index(2).each.name).using(duplicate) == ll1at2eachdup)
    assert(deltaModify(iss1)(_.each.index(1).name).using(duplicate) == ll1eachat1dup)
  }

  test("produce an empty sequence if given index does not exist") {
    assert(deltaModify(is1)(_.index(10).a4.a5.name).using(duplicate) == IndexedSeq.empty)
  }
}
