package test.rdts.deltalens.quicklens

import rdts.base.Bottom
import rdts.syntax.deltalens.*

class EnormousModifyAllTest extends munit.FunSuite {
  import EnormousModifyAllTest.*

  test("expand an enormous function") {
    val c6 = C6(1)
    val c5 = C5(c6, c6, c6, c6)
    val c4 = C4(c5, c5, c5, c5)
    val c3 = C3(c4, c4, c4, c4)
    val c2 = C2(c3, c3, c3, c3)
    val c1 = C1(c2, c2, c2, c2)

    // everything not on one of the paths is bottom
    val c6e = C6(2)
    val c5e = C5(c6e, Bottom.empty, Bottom.empty, Bottom.empty)
    val c4e = C4(c5e, Bottom.empty, Bottom.empty, Bottom.empty)
    val c3e = C3(c4e, Bottom.empty, Bottom.empty, Bottom.empty)
    val c2e = C2(c3e, Bottom.empty, Bottom.empty, Bottom.empty)
    val c1e = C1(c2e, c2e, c2e, c2e)

    val res = c1
      .deltaModifyAll(
        _.a.a.a.a.a.a,
        _.b.a.a.a.a.a,
        _.c.a.a.a.a.a,
        _.d.a.a.a.a.a
      )
      .using(_ + 1)
    assertEquals(res, c1e)
  }
}

object EnormousModifyAllTest {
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
      a: C6,
      b: C6,
      c: C6,
      d: C6
  ) derives Bottom

  case class C6(
      a: Int
  ) derives Bottom
}
