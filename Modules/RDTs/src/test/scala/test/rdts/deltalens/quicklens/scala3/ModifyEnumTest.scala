package test.rdts.deltalens.quicklens.scala3

import test.rdts.deltalens.quicklens.TestData.duplicate
import test.rdts.deltalens.quicklens.given
import rdts.base.Bottom
import rdts.syntax.deltalens.*

object EnumTestData {
  enum P3(val a: String):
      case C5(override val a: String, b: Int)            extends P3(a)
      case C6(override val a: String, c: Option[String]) extends P3(a)

  given Bottom[P3.C5] = Bottom.provide(P3.C5("", 0))
  given Bottom[P3.C6] = Bottom.provide(P3.C6("", None))

  val p3: P3    = P3.C5("c2", 0)
  val p3dup: P3 = P3.C5("c2c2", 0)
}

class ModifyEnumTest extends munit.FunSuite {
  import EnumTestData.{*, given}

  test("modify a field in an enum case") {
    assertEquals(deltaModify(p3)(_.a).using(duplicate), p3dup)
  }

  test("modify a field in an enum case with extension method") {
    assertEquals(p3.deltaModify(_.a).using(duplicate), p3dup)
  }
}
