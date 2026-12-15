package test.rdts.deltalens.quicklens.scala3

import rdts.base.Bottom
import test.rdts.deltalens.quicklens.given
import rdts.syntax.deltalens.*

object LiteralTypeTestData {
  case class Test(f: "foo") derives Bottom
  case class Test1[A](f: A) derives Bottom

  given Bottom["foo"] = Bottom.provide("foo")
}

class LiteralTypeTest extends munit.FunSuite {
  import LiteralTypeTestData.{*, given}

  test("modify a literal type field with an explicit parameter") {
    assertEquals(Test("foo").deltaModify["foo"](_.f).setTo("foo"), Test("foo"))
  }

  test("modify a literal type field as a type parameter with an explicit parameter") {
    assert(Test1["foo"]("foo").deltaModify["foo"](_.f).setTo("foo") == Test1("foo"))
  }

  test("not compile for a wrong literal type") {
    assert(compileErrors("""
      import rdts.syntax.deltalens.*
      
      case class Test1[A](f: A) derives Bottom
      
      Test1["foo"]("foo").deltaModify["foo"](_.f).setTo("bar")
    """).nonEmpty)
  }
}
