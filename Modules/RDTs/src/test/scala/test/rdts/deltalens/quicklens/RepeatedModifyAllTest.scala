package test.rdts.deltalens.quicklens

import rdts.base.Bottom
import rdts.syntax.deltalens.*

class RepeatedModifyAllTest extends munit.FunSuite {
  import RepeatedModifyAllTest.*

  test("expand a very long repeated function") {
    val c6 = C6(1)
    val c5 = C5(c6)
    val c4 = C4(c5)
    val c3 = C3(c4)
    val c2 = C2(c3)
    val c1 = C1(c2)

    val c6e = C6(2)
    val c5e = C5(c6e)
    val c4e = C4(c5e)
    val c3e = C3(c4e)
    val c2e = C2(c3e)
    val c1e = C1(c2e)

    val res = c1
      .deltaModifyAll(
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a
      )
      .setTo(2)
    assertEquals(res, c1e)
  }

  test("expand a very long repeated function correct number of times") {
    val c6 = C6(1)
    val c5 = C5(c6)
    val c4 = C4(c5)
    val c3 = C3(c4)
    val c2 = C2(c3)
    val c1 = C1(c2)

    val c6e = C6(11)
    val c5e = C5(c6e)
    val c4e = C4(c5e)
    val c3e = C3(c4e)
    val c2e = C2(c3e)
    val c1e = C1(c2e)

    val res = c1
      .deltaModifyAll(
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a,
        _.a.a.a.a.a.a
      )
      .using(_ + 1)
    assertEquals(res, c1e)
  }
}

object RepeatedModifyAllTest {
  case class C1(
      a: C2
  ) derives Bottom

  case class C2(
      a: C3
  ) derives Bottom

  case class C3(
      a: C4
  ) derives Bottom

  case class C4(
      a: C5
  ) derives Bottom

  case class C5(
      a: C6
  ) derives Bottom

  case class C6(
      a: Int
  ) derives Bottom
}
