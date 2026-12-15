package test.rdts.bespoke

import rdts.base.Lattice

object LatticeDerivationTest {
  given Lattice[Int] = math.max

  case object Single derives Lattice

  enum Level derives Lattice:
      case Low, Mid, High

  // nested types without instance are derived inline
  case class Point(x: Int, y: Int)
  sealed trait Shape
  case class Circle(center: Point, r: Int) extends Shape
  case class Square(corner: Point, side: Int) extends Shape
  case class Drawing[A](a: Point, b: Point, shape: Shape, level: Level, tag: Option[A]) derives Lattice

  // manual instances are used
  case class MinInt(n: Int)
  object MinInt { given Lattice[MinInt] = (l, r) => MinInt(math.min(l.n, r.n)) }
  case class WithManual(m: MinInt, n: Int) derives Lattice

  // recursive types
  case class Tree(value: Int, children: Map[String, Tree]) derives Lattice

  // private constructor, derived in the companion
  case class Priv private (n: Int)
  object Priv {
    def of(n: Int): Priv = Priv(n)
    given Lattice[Priv] = Lattice.derived
  }

  enum Workflow:
      case Draft(rev: Int)
      case Done(rev: Int)
}

class LatticeDerivationTest extends munit.FunSuite {
  import LatticeDerivationTest.{*, given}

  test("singleton") {
    assertEquals(Lattice.merge(Single, Single), Single)
    assert(Lattice.subsumption(Single, Single))
  }

  test("enum of singletons: later cases are larger") {
    assertEquals(Lattice.merge(Level.Low, Level.High), Level.High)
    assertEquals(Lattice.merge(Level.High, Level.Mid), Level.High)
    assert(Lattice.subsumption(Level.Low, Level.Mid))
    assert(!Lattice.subsumption(Level.High, Level.Mid))
  }

  test("nested products and sums without own instance") {
    val l = Drawing[Int](Point(1, 5), Point(0, 0), Circle(Point(1, 1), 3), Level.Low, Some(1))
    val r = Drawing[Int](Point(2, 4), Point(0, 7), Circle(Point(0, 2), 1), Level.Mid, None)
    assertEquals(
      Lattice.merge(l, r),
      Drawing[Int](Point(2, 5), Point(0, 7), Circle(Point(1, 2), 3), Level.Mid, Some(1))
    )
    // different cases: the later case wins
    assertEquals(Lattice.merge(l, r.copy(shape = Square(Point(0, 0), 0))).shape, Square(Point(0, 0), 0))
    assert(Lattice.subsumption(l.copy(b = Point(0, 0)), l.copy(b = Point(0, 1))))
    assert(!Lattice.subsumption(l, r))
    assert(Lattice.subsumption(l.copy(shape = Circle(Point(9, 9), 9)), l.copy(shape = Square(Point(0, 0), 0))))
  }

  test("manual field instances are used") {
    assertEquals(Lattice.merge(WithManual(MinInt(1), 1), WithManual(MinInt(2), 2)), WithManual(MinInt(1), 2))
  }

  test("recursive type") {
    val l = Tree(1, Map("a" -> Tree(1, Map.empty)))
    val r = Tree(0, Map("a" -> Tree(2, Map("x" -> Tree(3, Map.empty))), "b" -> Tree(4, Map.empty)))
    assertEquals(
      Lattice.merge(l, r),
      Tree(1, Map("a" -> Tree(2, Map("x" -> Tree(3, Map.empty))), "b" -> Tree(4, Map.empty)))
    )
    assert(Lattice.subsumption(Tree(0, Map("a" -> Tree(1, Map.empty))), Lattice.merge(l, r)))
  }

  test("sum lattice with custom ordering of the cases") {
    val reversed = Lattice.sumLattice[Workflow](using Ordering.Int.reverse)
    assertEquals(reversed.merge(Workflow.Draft(1), Workflow.Done(5)), Workflow.Draft(1))
    assertEquals(reversed.merge(Workflow.Draft(1), Workflow.Draft(5)), Workflow.Draft(5))
    assert(reversed.subsumption(Workflow.Done(5), Workflow.Draft(1)))

    val natural = Lattice.derived[Workflow]
    assertEquals(natural.merge(Workflow.Draft(1), Workflow.Done(5)), Workflow.Done(5))
  }

  test("private constructor, derived in the companion") {
    assertEquals(Lattice.merge(Priv.of(1), Priv.of(3)), Priv.of(3))
  }
}
