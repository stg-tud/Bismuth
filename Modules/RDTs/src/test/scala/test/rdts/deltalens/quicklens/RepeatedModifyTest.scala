package test.rdts.deltalens.quicklens

import rdts.base.Bottom
import rdts.syntax.deltalens.*

class RepeatedModifyTest extends munit.FunSuite {
  import RepeatedModifyTest.*

  test("properly handle repeated modify invocations for different fields") {
    val c = C(B(1, 1, 1, 1, 1))
    assertEquals(
      c
        .deltaModify(_.b.a1)
        .setTo(2.0d)
        .deltaModify(_.b.a2)
        .setTo(3.0d)
        .deltaModify(_.b.a3)
        .setTo(4.0d)
        .deltaModify(_.b.a4)
        .setTo(5.0d)
        .deltaModify(_.b.a5)
        .setTo(6.0d),
      // each delta is computed on the previous delta, so only the last modification remains
      C(B(0, 0, 0, 0, 6))
    )
  }

  test("properly handle repeated modify invocations for the same field") {
    val c = C(B(1, 1, 1, 1, 1))
    assertEquals(
      c
        .deltaModify(_.b.a1)
        .setTo(0.0d)
        .deltaModify(_.b.a1)
        .setTo(1.0d)
        .deltaModify(_.b.a1)
        .setTo(2.0d)
        .deltaModify(_.b.a1)
        .setTo(3.0d)
        .deltaModify(_.b.a1)
        .setTo(4.0d),
      C(B(4, 0, 0, 0, 0))
    )
  }
}

object RepeatedModifyTest {
  case class B(a1: Double, a2: Double, a3: Double, a4: Double, a5: Double) derives Bottom
  case class C(b: B) derives Bottom
}
