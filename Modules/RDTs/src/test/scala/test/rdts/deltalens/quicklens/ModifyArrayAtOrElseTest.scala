package test.rdts.deltalens.quicklens

import test.rdts.deltalens.quicklens.TestData.*
import rdts.syntax.deltalens.*

class ModifyArrayAtOrElseTest extends munit.FunSuite {

  test("modify an existing element using atOrElse") {
    assert(deepEquals(deltaModify(ar1)(_.atOrElse(2, A3(A4(A5("default")))).a4.a5.name).using(duplicate), l1at2dup))
  }

  test("place the modified default at a missing index") {
    assert(deepEquals(
      deltaModify(ar1)(_.atOrElse(10, A3(A4(A5("def")))).a4.a5.name).using(duplicate),
      // positions before the index (including the gap after the current end) are bottom
      List.fill(10)(bottomA3) :+ A3(A4(A5("defdef")))
    ))
  }
}
