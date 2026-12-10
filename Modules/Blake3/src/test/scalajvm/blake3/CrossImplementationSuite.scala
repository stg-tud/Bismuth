package blake3

import java.util.SplittableRandom

import pt.kcry.blake3.Blake3 as ScalaBlake3

/** All implementations must agree on every input. */
class CrossImplementationSuite extends munit.FunSuite {

  private val sizes: Seq[Int] = Seq(0, 1, 3, 63, 64, 65, 1023, 1024, 1025, 4096, 16 * 1024 + 7, 1 << 20)

  private def pureScala(data: Array[Byte]): Seq[Byte] = ScalaBlake3.newHasher().update(data).done(32).toSeq

  test("native (FFM) and pure Scala digests agree") {
    val random = new SplittableRandom(42)
    sizes.foreach { size =>
      val data = new Array[Byte](size)
      random.nextBytes(data)
      assertEquals(pureScala(data), Blake3.hash(data).toSeq, s"size $size")
    }
  }

  test("text input matches") {
    val text = "The quick brown fox jumps over the lazy dog"
    assertEquals(ScalaBlake3.newHasher().update(text).done(32).toSeq, Blake3.hash(text).toSeq)
  }
}
