package test.rdts.corestructs

import munit.FunSuite
import _root_.rdts.time.ArrayRanges

class ArrayRangesPartialOrderTest extends FunSuite {

  private val po = ArrayRanges.partialOrder

  /** Oracle: the order is set inclusion. */
  private def expected(x: Set[Long], y: Set[Long]): Option[Int] =
    if x == y then Some(0)
    else if x.subsetOf(y) then Some(-1)
    else if y.subsetOf(x) then Some(1)
    else None

  test("regression: ranges left over after the other side is exhausted") {
    val big   = ArrayRanges.elems(0, 5)
    val small = ArrayRanges.elems(0)
    assertEquals(po.tryCompare(big, small), Some(1))
    assertEquals(po.tryCompare(small, big), Some(-1))
    assertEquals(po.tryCompare(ArrayRanges.elems(0, 1, 2, 7), ArrayRanges.elems(0, 1, 2)), Some(1))
    assertEquals(po.tryCompare(ArrayRanges.elems(0), ArrayRanges.elems(0, 3, 4)), Some(-1))
  }

  test("empty ranges") {
    assertEquals(po.tryCompare(ArrayRanges.empty, ArrayRanges.empty), Some(0))
    assertEquals(po.tryCompare(ArrayRanges.empty, ArrayRanges.elems(3)), Some(-1))
    assertEquals(po.tryCompare(ArrayRanges.elems(3), ArrayRanges.empty), Some(1))
  }

  test("agrees with set inclusion for all pairs of subsets of 0..7") {
    val universe = 8
    val subsets: Vector[Set[Long]] =
      (0 until (1 << universe)).map(mask => (0 until universe).filter(i => (mask & (1 << i)) != 0).map(_.toLong).toSet).toVector

    // two construction paths, so differently-sized internal arrays are exercised
    def viaFrom(s: Set[Long]): ArrayRanges = ArrayRanges.from(s)
    def viaAdd(s: Set[Long]): ArrayRanges  = s.toList.sorted.reverse.foldLeft(ArrayRanges.empty)(_ `add` _)

    for sx <- subsets; sy <- subsets do {
      val exp = expected(sx, sy)
      for build <- List(viaFrom, viaAdd) do {
        val rx = build(sx)
        val ry = build(sy)
        assertEquals(po.tryCompare(rx, ry), exp, s"x=$rx y=$ry")
        assertEquals(po.tryCompare(ry, rx), exp.map(-_), s"(flipped) x=$rx y=$ry")
        assertEquals(po.lteq(rx, ry), exp.exists(_ <= 0), s"lteq x=$rx y=$ry")
      }
      // the same set built two different ways must compare equal
      assertEquals(po.tryCompare(viaFrom(sx), viaAdd(sx)), Some(0))
    }
  }
}
