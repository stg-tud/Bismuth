package blake3

import java.nio.charset.StandardCharsets

import pt.kcry.blake3.{Blake3 as KcryBlake3, Hasher as KcryHasher}

/** Scala.js polyfill for the JVM facade, backed by the pure Scala implementation `pt.kcry:blake3`.
  *
  * Mirrors the platform independent part of the JVM API (hashing, keyed hashing, incremental hashing); the native
  * library accessors (`platform`, `libraryPath`) only exist on the JVM.
  */
object Blake3 {

  /** Default digest size (`BLAKE3_OUT_LEN`). */
  val OutLen: Int = 32

  /** Key length for keyed mode (`BLAKE3_KEY_LEN`). */
  val KeyLen: Int = 32

  // --- one-shot API -------------------------------------------------------

  /** Hashes `input`, returning `outLen` bytes (32 is the recommended default). */
  def hash(input: Array[Byte], outLen: Int = OutLen): Array[Byte] =
    KcryBlake3.newHasher().update(input).done(outLen)

  /** Hashes `len` bytes of `input` starting at `offset` into `out`. */
  def hashInto(input: Array[Byte], offset: Int, len: Int, out: Array[Byte], outOffset: Int, outLen: Int): Unit =
      checkRange(input, offset, len)
      checkRange(out, outOffset, outLen)
      KcryBlake3.newHasher().update(input, offset, len).done(out, outOffset, outLen)

  /** Hashes the UTF-8 encoding of `input`. */
  def hash(input: String): Array[Byte] = hash(input.getBytes(StandardCharsets.UTF_8), OutLen)

  /** Hashes the UTF-8 encoding of `input`, returning `outLen` bytes. */
  def hash(input: String, outLen: Int): Array[Byte] = hash(input.getBytes(StandardCharsets.UTF_8), outLen)

  /** Keyed hashing (MAC/PRF); `key` must be exactly [[KeyLen]] bytes. */
  def hashKeyed(key: Array[Byte], input: Array[Byte], outLen: Int = OutLen): Array[Byte] =
      require(key.length == KeyLen, s"key must be $KeyLen bytes, got ${key.length}")
      KcryBlake3.newKeyedHasher(key).update(input).done(outLen)

  /** A new incremental hasher. Close it when done, for parity with the JVM version. */
  def newHasher(): Hasher = new Hasher(KcryBlake3.newHasher())

  // --- incremental API ----------------------------------------------------

  /** Incremental hasher.
    *
    * `finish` finalises a copy of the state, so more input may be added afterwards (useful for XOF-style streaming
    * output).
    */
  final class Hasher private[blake3] (private val underlying: KcryHasher) extends AutoCloseable {

    private var open = true

    /** Adds all of `bytes` to the hasher state. */
    def update(bytes: Array[Byte]): this.type = update(bytes, 0, bytes.length)

    /** Adds `len` bytes of `bytes`, starting at `offset`. */
    def update(bytes: Array[Byte], offset: Int, len: Int): this.type =
        checkOpen()
        checkRange(bytes, offset, len)
        if len > 0 then underlying.update(bytes, offset, len): Unit
        this

    /** Returns `outLen` output bytes for the input seen so far. */
    def finish(outLen: Int = OutLen): Array[Byte] =
        checkOpen()
        underlying.done(outLen)

    /** Fills `out` with the digest of the input seen so far. */
    def finish(out: Array[Byte]): Unit =
        checkOpen()
        underlying.done(out)

    def close(): Unit = open = false

    private def checkOpen(): Unit = if !open then throw new IllegalStateException("hasher is already closed")
  }

  private def checkRange(bytes: Array[Byte], offset: Int, len: Int): Unit =
    require(
      offset >= 0 && len >= 0 && offset + len <= bytes.length,
      s"range [${offset}, ${offset + len}) out of bounds for an array of length ${bytes.length}",
    )
}
