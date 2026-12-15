package test.rdts.deltalens.quicklens

import rdts.base.Bottom
import rdts.syntax.deltalens.*

import scala.annotation.{nowarn, unused}

class SecondParamListTest extends munit.FunSuite {
  test("modify an object with second implicit param list") {

    @nowarn("id=E198")
    case class State(inside: Boolean)(implicit d: Double)

    val d: Double = 1.0

    val state1 = State(true)(using d)

    given dd: Double = d
    // no Mirror for classes with a second parameter list
    given Bottom[State] = Bottom.provide(State(false))
    val state2       = state1.deltaModify(_.inside).setTo(true)

    // equality only considers the first parameter list
    assertEquals(state1, state2)
  }

  test("should give a meaningful error for an object with more than one non-implicit param list") {

    case class State(inside: Boolean)(d: Double)

    val d: Double = 1.0

    @unused val state1 = State(true)(d)

    @unused given dd: Double = d

    assert(compileErrors("state1.deltaModify(_.inside).setTo(true)").nonEmpty)
  }
}
