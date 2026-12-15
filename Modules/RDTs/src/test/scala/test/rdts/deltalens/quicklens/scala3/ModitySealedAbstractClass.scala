package test.rdts.deltalens.quicklens.scala3

import test.rdts.deltalens.quicklens.TestData.*
import rdts.syntax.deltalens.*

class ModitySealedAbstractClass extends munit.FunSuite {
  test("Modify abstract class hierarchy") {
    assertEquals(invInt.deltaModify(_.typ).setTo(Type("Long")), invLong)
  }
}
