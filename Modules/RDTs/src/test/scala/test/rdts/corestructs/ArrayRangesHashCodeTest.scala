
package test.rdts.corestructs

import munit.FunSuite

import scala.collection.immutable.HashSet
import rdts.time.ArrayRanges
import rdts.time.Dots
import rdts.time.Dot

class ArrayRangesHashCodeTest extends FunSuite {

  private val universe = 8

  private val subsets: Vector[Set[Long]] =
    (0 until (1 << universe)).map { mask =>
      (0 until universe).filter(i => (mask & (1 << i)) != 0).map(_.toLong).toSet
    }.toVector

  // Different construction paths give different internal array capacities
  // (`used` < `inner.length`), without the test touching those fields.
  private def viaFrom(s: Set[Long]): ArrayRanges  = ArrayRanges.from(s)
  private def viaAdd(s: Set[Long]): ArrayRanges   = s.toList.sorted.reverse.foldLeft(ArrayRanges.empty)(_ `add` _)
  private def viaUnion(s: Set[Long]): ArrayRanges =
    s.foldLeft(ArrayRanges.empty)((acc, t) => acc `union` ArrayRanges.elems(t))

  private val builders: List[Set[Long] => ArrayRanges] = List(viaFrom, viaAdd, viaUnion)

  test("hashCode is stable across calls on the same instance") {
    for s <- subsets; build <- builders do {
      val r = build(s)
      assertEquals(r.hashCode(), r.hashCode(), s"unstable hash for $r")
    }
  }

  test("equal ranges have equal hashCodes, however they were built") {
    for s <- subsets do {
      val rs = builders.map(_(s))
      for a <- rs; b <- rs do {
        assertEquals(a, b)                        // guard: the premise holds, test is not vacuous
        assertEquals(a.hashCode(), b.hashCode(), s"equal but different hash: $a / $b")
      }
    }
  }

  test("empty ranges hash equally, including a computed empty with a larger backing array") {
    val computedEmpty = ArrayRanges.elems(1, 2, 3).subtract(ArrayRanges.elems(1, 2, 3))
    assert(computedEmpty.isEmpty)
    assertEquals(computedEmpty, ArrayRanges.empty)
    assertEquals(computedEmpty.hashCode(), ArrayRanges.empty.hashCode())
    assertEquals(ArrayRanges.from(Nil).hashCode(), ArrayRanges.empty.hashCode())
  }

  test("hash-based collections find ranges built a different way") {
    val set = HashSet.from(subsets.map(viaFrom))
    assertEquals(set.size, subsets.size)
    for s <- subsets do {
      assert(set.contains(viaAdd(s)), s"missing ${viaAdd(s)}")
      assert(set.contains(viaUnion(s)), s"missing ${viaUnion(s)}")
    }
    // all builders together collapse to one entry per distinct set
    assertEquals(HashSet.from(subsets.flatMap(s => builders.map(_(s)))).size, subsets.size)
  }

  test("Dots inherits a consistent hashCode") {
    val a = Dots.from(List(Dot(rdts.base.Uid.predefined("a"), 0), Dot(rdts.base.Uid.predefined("a"), 5)))
    val b = Dots.empty.add(rdts.base.Uid.predefined("a"), 5).add(rdts.base.Uid.predefined("a"), 0)
    assertEquals(a, b)
    assertEquals(a.hashCode(), b.hashCode())
    assert(HashSet(a).contains(b))
  }
}