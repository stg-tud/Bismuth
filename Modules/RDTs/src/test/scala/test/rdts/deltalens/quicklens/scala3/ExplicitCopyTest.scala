package test.rdts.deltalens.quicklens.scala3

import test.rdts.deltalens.quicklens.given
import rdts.base.Bottom
import rdts.syntax.deltalens.*

class ExplicitCopyTest extends munit.FunSuite {
  test("modify a class with an explicit copy method") {
    case class V(x: Double, y: Double) derives Bottom
    class Vec(val v: V) {
      def x: Double                                   = v.x
      def y: Double                                   = v.y
      def copy(x: Double = v.x, y: Double = v.y): Vec = new Vec(V(x, y)) {}
      def show: String                                = s"Vec(${v.x}, ${v.y})"
    }
    object Vec {
      def apply(x: Double, y: Double): Vec = new Vec(V(x, y)) {}
    }

    given Bottom[Vec] = Bottom.provide(Vec(0, 0))

    val vec      = Vec(1, 2)
    val modified = vec.deltaModify(_.x).using(_ + 1)
    val expected = Vec(2, 0)
    assertEquals(modified.show, expected.show)
  }

  test("modify a class that has a method with the same name as a field") {
    final case class PathItem() derives Bottom
    final case class Paths(
        pathItems: Map[String, PathItem] = Map.empty
    ) derives Bottom
    final case class Docs(
        paths: Paths = Paths()
    ) derives Bottom {
      def paths(paths: Paths): Docs = copy(paths = paths)
    }
    val docs = Docs()
    val r    = docs.deltaModify(_.paths.pathItems).using(m => m + ("a" -> PathItem()))
    assertEquals(r.paths.pathItems, Map("a" -> PathItem()))
  }

  test("modify a case class with an additional explicit copy") {
    case class Frozen(state: String, ext: Int) derives Bottom {
      def copy(stateC: Char): Frozen = Frozen(stateC.toString, ext)
    }

    val f = Frozen("A", 0)
    val r = f.deltaModify(_.state).setTo("B")
    assertEquals(r.state, "B")
  }

  test("modify a case class with an ambiguous additional explicit copy") {
    case class Frozen(state: String, ext: Int) derives Bottom {
      def copy(state: String): Frozen = Frozen(state, ext)
    }

    val f = Frozen("A", 0)
    val r = f.deltaModify(_.state).setTo("B")
    assertEquals(r.state, "B")
  }

  test("modify a class with two explicit copy methods") {
    class Frozen(val state: String, val ext: Int) {
      def copy(state: String = state, ext: Int = ext): Frozen = new Frozen(state, ext)
      def copy(state: String): Frozen                         = new Frozen(state, ext)
    }

    given Bottom[Frozen] = Bottom.provide(new Frozen("", 0))

    val f = new Frozen("A", 0)
    val r = f.deltaModify(_.state).setTo("B")
    assertEquals(r.state, "B")
  }

  test("modify a case class with an ambiguous additional explicit copy and pick the synthetic one first") {
    var accessed = 0
    case class Frozen(state: String, ext: Int) derives Bottom {
      def copy(state: String): Frozen =
          accessed += 1
          Frozen(state, ext)
    }

    val f = Frozen("A", 0)
    f.deltaModify(_.state).setTo("B")
    assertEquals(accessed, 0)
  }

  test("not compile when modifying a field which is not present as a copy parameter") {
    assert(compileErrors("""
    case class Content(x: String) derives Bottom

    class A(val c: Content) {
      def copy(x: String = c.x): A = new A(Content(x))
    }

    val a = new A(Content("A"))
    val am = a.deltaModify(_.c).setTo(Content("B"))
    """).nonEmpty)
  }

  // TODO: Would be nice to be able to handle this case. Based on the types, it
  // is obvious, that the explicit copy should be picked, but I'm not sure if we
  // can get that information

  // it should "pick the correct copy method, based on the type" in {
  //   case class Frozen(state: String, ext: Int) {
  //     def copy(state: Char): Frozen =
  //       Frozen(state.toString, ext)
  //   }

  //   val f = Frozen("A", 0)
  //   f.deltaModify(_.state).setTo('B')
  // }
}
