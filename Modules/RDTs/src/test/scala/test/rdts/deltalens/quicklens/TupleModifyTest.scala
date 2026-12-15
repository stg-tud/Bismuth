package test.rdts.deltalens.quicklens

import rdts.base.Bottom
import rdts.syntax.deltalens.*

class TupleModifyTest extends munit.FunSuite {
  test("modify case classes using setTo") {
    case class Pair(a: Int, b: Int) derives Bottom
    val p        = Pair(5, 1)
    val modified = p.deltaModify(_.b).setTo(2)
    assertEquals(modified, Pair(0, 2))
  }
  test("modify tuples using setTo") {
    val tuple    = (5, 1)
    val modified = tuple.deltaModify(_._2).setTo(2)
    assertEquals(modified, (0, 2))
  }
  test("modify tuples using using") {
    val tuple4   = (0, 1, 2, 3)
    val modified = tuple4.deltaModify(_._3).using(_ + 1)
    assertEquals(modified, (0, 0, 3, 0))
  }

  test("modify tuples using multiple modify") {
    val tuple4   = (0, 1, 2, 3)
    val modified = tuple4.deltaModify(_._3).using(_ + 1).deltaModify(_._4).using(_ + 1)
    // the second delta is computed on the first delta, and only contains its own modification
    assertEquals(modified, (0, 0, 0, 1))
  }
}
