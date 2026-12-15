package test.rdts.deltalens.quicklens

import rdts.base.Bottom
import rdts.syntax.deltalens.*

class HugeModifyTest extends munit.FunSuite {
  import HugeModifyTestData.*

  test("expand a huge function") {
    val c5 = C5(1)
    val c4 = C4(c5, c5, c5, c5)
    val c3 = C3(c4, c4, c4, c4)
    val c2 = C2(c3, c3, c3, c3)
    val c1 = C1(c2, c2, c2, c2)

    // everything not on one of the paths is bottom
    val c5e = C5(2)
    val c4e = C4(c5e, Bottom.empty, Bottom.empty, Bottom.empty)
    val c3e = C3(c4e, Bottom.empty, Bottom.empty, Bottom.empty)
    val c2e = C2(c3e, Bottom.empty, Bottom.empty, Bottom.empty)
    val c1e = C1(c2e, c2e, c2e, Bottom.empty)

    val res = c1
      .deltaModifyAll(
        _.a.a.a.a.a,
        _.b.a.a.a.a,
        _.c.a.a.a.a
      )
      .using(_ + 1)
    assertEquals(res, c1e)
  }
}

object HugeModifyTestData {
  case class C1(
      a: C2,
      b: C2,
      c: C2,
      d: C2
  ) derives Bottom

  case class C2(
      a: C3,
      b: C3,
      c: C3,
      d: C3
  ) derives Bottom

  case class C3(
      a: C4,
      b: C4,
      c: C4,
      d: C4
  ) derives Bottom

  case class C4(
      a: C5,
      b: C5,
      c: C5,
      d: C5
  ) derives Bottom

  case class C5(
      a: Int
  ) derives Bottom
}
