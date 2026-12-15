package test.rdts.deltalens.quicklens.scala3

import rdts.base.Bottom

class CompileTimeTest extends munit.FunSuite {
  // #114
  test("not compile for too long in case of chained modify invocations") {
    val start = System.currentTimeMillis()
    assert(compileErrors("""
      case class B(a1: Double, a2: Double, a3: Double, a4: Double, a5: Double) derives Bottom
      case class C(b: B) derives Bottom
      
      import rdts.syntax.deltalens.*
      import test.rdts.deltalens.quicklens.given
      
      val c = C(B(1, 1, 1, 1, 1))
      c
        .deltaModify(_.b.a1).setTo("")
        .deltaModify(_.b.a2).setTo("")
        .deltaModify(_.b.a3).setTo("")
        .deltaModify(_.b.a4).setTo("")
        .deltaModify(_.b.a5).setTo("")
  """).nonEmpty)
    val end = System.currentTimeMillis()
    assert((end - start) <= 5000L) // that's a lot anyway
  }
}
