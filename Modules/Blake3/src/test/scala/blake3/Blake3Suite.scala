package blake3

import java.nio.charset.StandardCharsets.UTF_8
import java.util.HexFormat

class Blake3Suite extends munit.FunSuite {

  // expected values are given in the notation of the upstream test vectors, i.e. parsed, never formatted
  private val Hex = HexFormat.of()

  private def digest(s: String): Seq[Byte] = Blake3.hash(s.getBytes(UTF_8)).toSeq

  private def digest(s: String, outLen: Int): Seq[Byte] = Blake3.hash(s.getBytes(UTF_8), outLen).toSeq

  // Official test vectors (test_vectors/test_vectors.json upstream).
  test("empty input") {
    assertEquals(digest(""), Hex.parseHex("af1349b9f5f9a1a6a0404dea36dcc9499bcb25c9adc112b7cc9a93cae41f3262").toSeq)
  }

  test("abc") {
    assertEquals(digest("abc"), Hex.parseHex("6437b3ac38465133ffb63b75273a8db548c558465d79db03fd359c6cd5bd9d85").toSeq)
  }

  test("default output length is 32 bytes") {
    assertEquals(Blake3.hash("abc").length, Blake3.OutLen)
  }

  test("extended output (XOF) matches the reference implementation") {
    assertEquals(
      digest("abc", 131),
      Hex.parseHex(
        "6437b3ac38465133ffb63b75273a8db548c558465d79db03fd359c6cd5bd9d85" +
        "1fb250ae7393f5d02813b65d521a0d492d9ba09cf7ce7f4cffd900f23374bf0b" +
        "c08a1fb0b38ed276181ccbd9f7b7edbddf9f86404ad7929605f6ffa3fb1ac879" +
        "83105f013384f2f11d38879c985d47003804b905f0c38975e28d36804bb60d8c" +
        "303653",
      ).toSeq,
    )
  }

  test("incremental == one-shot, split at awkward boundaries") {
    val data   = Array.tabulate[Byte](4096 + 7)(i => (i % 251).toByte)
    val expect = Blake3.hash(data).toSeq
    for split <- Seq(0, 1, 63, 64, 65, 1024, 2048, 4095) do
        val h = Blake3.newHasher()
        try
            h.update(data, 0, split)
            h.update(data, split, data.length - split)
            assertEquals(h.finish().toSeq, expect, s"split at $split")
        finally h.close()
  }

  test("finish can be called repeatedly and more input can follow") {
    val h = Blake3.newHasher()
    try
        h.update("abc".getBytes(UTF_8))
        assertEquals(h.finish().toSeq, digest("abc"))
        assertEquals(h.finish().toSeq, digest("abc"))
        h.update("def".getBytes(UTF_8))
        assertEquals(h.finish().toSeq, digest("abcdef"))
    finally h.close()
  }

  test("keyed hashing matches the reference implementation") {
    val key  = Array.fill[Byte](Blake3.KeyLen)(1)
    val key2 = Array.fill[Byte](Blake3.KeyLen)(2)
    val msg  = "message".getBytes(UTF_8)
    assertEquals(
      Blake3.hashKeyed(key, msg).toSeq,
      Hex.parseHex("286f2cda02dfeefe059c2427b1fee2df673bae1910cc603a5be2c1e7bdff3139").toSeq,
    )
    assert(!Blake3.hashKeyed(key, msg).sameElements(Blake3.hashKeyed(key2, msg)))
    intercept[IllegalArgumentException](Blake3.hashKeyed(Array[Byte](1), msg))
  }

  test("hashInto respects input and output offsets") {
    val data = "xxabcdefgyy".getBytes(UTF_8) // "abcdefg" at offset 2
    val out  = new Array[Byte](40)
    Blake3.hashInto(data, 2, 7, out, 4, 32)
    assertEquals(out.slice(4, 36).toSeq, digest("abcdefg"))
    assert(out.take(4).forall(_ == 0) && out.drop(36).forall(_ == 0), "wrote outside the window")
  }

  test("closed hasher rejects further use") {
    val h = Blake3.newHasher()
    h.close()
    intercept[IllegalStateException](h.finish())
  }

  test("native library is loaded from the classpath") {
    assert(Blake3.libraryPath.contains("blake3"), Blake3.libraryPath)
    assert(java.nio.file.Files.isRegularFile(java.nio.file.Path.of(Blake3.libraryPath)))
    assert(Blake3.platform.matches("(macos|linux)-(aarch64|x86_64)"), Blake3.platform)
  }
}
