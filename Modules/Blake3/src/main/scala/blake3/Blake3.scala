package blake3

import java.lang.foreign.{Arena, FunctionDescriptor, Linker, MemorySegment, SymbolLookup, ValueLayout}
import java.lang.invoke.MethodHandle
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}

import blake3.internal.Downcalls

/** Scala facade over the BLAKE3 C library that this build compiles and packages.
  *
  * The native library is loaded from the classpath resource `native/<os>-<arch>/libblake3.{dylib,so}` on first use.
  *
  * Digests are returned as raw bytes; format them with `java.util.HexFormat` where you need a textual representation.
  *
  * {{{
  * val digest: Array[Byte] = Blake3.hash("hello") // one-shot
  * val h                   = Blake3.newHasher()   // streaming
  * try { h.update("a"); h.update("b"); h.finish() } finally h.close()
  * }}}
  *
  * The call path is optimised for small inputs: input and output are passed as heap segment views of the Java arrays
  * (pinned by the JVM for the call) and a one-shot hash is a single downcall that keeps the hasher state on the C stack,
  * so a hash of a byte array costs no allocation besides the result.
  */
object Blake3 {

  /** `sizeof(blake3_hasher)` upstream is 1912 bytes; round up for headroom. */
  private val StateBytes = 4096L

  /** Default digest size (`BLAKE3_OUT_LEN`). */
  val OutLen: Int = 32

  /** Key length for keyed mode (`BLAKE3_KEY_LEN`). */
  val KeyLen: Int = 32

  // --- one-shot API -------------------------------------------------------

  /** Hashes `input`, returning `outLen` bytes (32 is the recommended default).
    *
    * One downcall: `blake3_hash_once` keeps the hasher state on the C stack.
    */
  def hash(input: Array[Byte], outLen: Int = OutLen): Array[Byte] =
      val out = new Array[Byte](outLen)
      Downcalls.hashOnce(
        Ffi.hashOnce,
        Ffi.view(input, 0, input.length),
        input.length.toLong,
        MemorySegment.ofArray(out),
        outLen.toLong,
      )
      out

  /** Hashes `len` bytes of `input` starting at `offset` into `out`. */
  def hashInto(input: Array[Byte], offset: Int, len: Int, out: Array[Byte], outOffset: Int, outLen: Int): Unit =
    Downcalls.hashOnce(
      Ffi.hashOnce,
      Ffi.view(input, offset, len),
      len.toLong,
      Ffi.view(out, outOffset, outLen),
      outLen.toLong,
    )

  /** Hashes the UTF-8 encoding of `input`. */
  def hash(input: String): Array[Byte] = hash(input.getBytes(StandardCharsets.UTF_8), OutLen)

  /** Hashes the UTF-8 encoding of `input`, returning `outLen` bytes. */
  def hash(input: String, outLen: Int): Array[Byte] = hash(input.getBytes(StandardCharsets.UTF_8), outLen)

  /** Keyed hashing (MAC/PRF); `key` must be exactly [[KeyLen]] bytes. */
  def hashKeyed(key: Array[Byte], input: Array[Byte], outLen: Int = OutLen): Array[Byte] =
      require(key.length == KeyLen, s"key must be $KeyLen bytes, got ${key.length}")
      val out = new Array[Byte](outLen)
      Downcalls.hashOnceKeyed(
        Ffi.hashOnceKeyed,
        MemorySegment.ofArray(key),
        Ffi.view(input, 0, input.length),
        input.length.toLong,
        MemorySegment.ofArray(out),
        outLen.toLong,
      )
      out

  /** A new incremental hasher. Owns native memory: close it when done. */
  def newHasher(): Hasher = Hasher.inArena(Arena.ofConfined())

  // --- incremental API ----------------------------------------------------

  /** Incremental hasher bound to a confined [[Arena]]; use from one thread only.
    *
    * `finish` finalises a copy of the state, so more input may be added afterwards (useful for XOF-style streaming
    * output).
    */
  final class Hasher private[blake3] (private val arena: Arena, private val state: MemorySegment)
      extends AutoCloseable {

    private var open = true

    /** Adds all of `bytes` to the hasher state. */
    def update(bytes: Array[Byte]): this.type = update(bytes, 0, bytes.length)

    /** Adds `len` bytes of `bytes`, starting at `offset` (no copying). */
    def update(bytes: Array[Byte], offset: Int, len: Int): this.type =
        checkOpen()
        if len > 0 then Downcalls.update(Ffi.update, state, Ffi.view(bytes, offset, len), len.toLong)
        this

    /** Returns `outLen` output bytes for the input seen so far. */
    def finish(outLen: Int = OutLen): Array[Byte] =
        checkOpen()
        val out = new Array[Byte](outLen)
        Downcalls.finalizeHash(Ffi.finalizeHash, state, MemorySegment.ofArray(out), outLen.toLong)
        out

    /** Fills `out` with the digest of the input seen so far. */
    def finish(out: Array[Byte]): Unit =
        checkOpen()
        Downcalls.finalizeHash(Ffi.finalizeHash, state, MemorySegment.ofArray(out), out.length.toLong)

    def close(): Unit =
      if open then
          open = false
          arena.close()

    private def checkOpen(): Unit = if !open then throw new IllegalStateException("hasher is already closed")
  }

  private[blake3] object Hasher {

    def inArena(arena: Arena): Hasher =
        val state = arena.allocate(StateBytes)
        Downcalls.init(Ffi.init, state)
        new Hasher(arena, state)

    def keyedInArena(arena: Arena, key: Array[Byte]): Hasher =
        val state = arena.allocate(StateBytes)
        Downcalls.initKeyed(Ffi.initKeyed, state, MemorySegment.ofArray(key))
        new Hasher(arena, state)
  }

  // --- FFM bindings -------------------------------------------------------

  private[blake3] object Ffi {

    NativeLibrary.loadOnce()

    private val linker = Linker.nativeLinker()
    private val lookup = SymbolLookup.loaderLookup()

    private def pointer = ValueLayout.ADDRESS

    private def bind(name: String, params: ValueLayout*): MethodHandle =
        val symbol = lookup
          .find(name)
          .orElseThrow(() => new UnsatisfiedLinkError(s"symbol '$name' not found in ${NativeLibrary.path}"))
        // critical(true): the target is a short, pure computation that never calls back into Java, which lets the linker
        // skip the state-transition overhead; the flag also permits heap-backed segments (pinned for the call), i.e.
        // byte[] in / byte[] out without a copy.
        linker.downcallHandle(symbol, FunctionDescriptor.ofVoid(params*), Linker.Option.critical(true))

    /** void blake3_hasher_init(blake3_hasher *self) */
    val init: MethodHandle = bind("blake3_hasher_init", pointer)

    /** void blake3_hasher_init_keyed(blake3_hasher *self, const uint8_t key[32]) */
    val initKeyed: MethodHandle = bind("blake3_hasher_init_keyed", pointer, pointer)

    /** void blake3_hasher_update(blake3_hasher *self, const void *input, size_t len) */
    val update: MethodHandle = bind("blake3_hasher_update", pointer, pointer, ValueLayout.JAVA_LONG)

    /** void blake3_hasher_finalize(const blake3_hasher *self, uint8_t *out, size_t len) */
    val finalizeHash: MethodHandle = bind("blake3_hasher_finalize", pointer, pointer, ValueLayout.JAVA_LONG)

    /** void blake3_hash_once(const void *in, size_t in_len, uint8_t *out, size_t out_len) */
    val hashOnce: MethodHandle =
      bind("blake3_hash_once", pointer, ValueLayout.JAVA_LONG, pointer, ValueLayout.JAVA_LONG)

    /** void blake3_hash_once_keyed(const uint8_t key[32], const void *in, size_t, uint8_t *out, size_t) */
    val hashOnceKeyed: MethodHandle =
      bind("blake3_hash_once_keyed", pointer, pointer, ValueLayout.JAVA_LONG, pointer, ValueLayout.JAVA_LONG)

    /** Zero-copy heap view of `len` bytes of `bytes` starting at `offset`. */
    def view(bytes: Array[Byte], offset: Int, len: Int): MemorySegment =
        require(
          offset >= 0 && len >= 0 && offset + len <= bytes.length,
          s"range [${offset}, ${offset + len}) out of bounds for an array of length ${bytes.length}",
        )
        val all = MemorySegment.ofArray(bytes)
        if offset == 0 && len == bytes.length then all else all.asSlice(offset.toLong, len.toLong)
  }

  // --- native library loading ---------------------------------------------

  private[blake3] object NativeLibrary {

    @volatile private var loaded: Option[Path] = None

    def loadOnce(): Unit = synchronized {
      if loaded.isEmpty then
          val name     = System.mapLibraryName("blake3") // libblake3.dylib / libblake3.so
          val resource = s"/native/$platformName/$name"
          val stream   = Option(Blake3.getClass.getResourceAsStream(resource)).getOrElse {
            throw new UnsatisfiedLinkError(
              s"$resource is not on the classpath - did the build package the native library for $platformName?",
            )
          }
          val dir = Files.createTempDirectory("blake3-")
          dir.toFile.deleteOnExit()
          val target = dir.resolve(name)
          try Files.copy(stream, target, StandardCopyOption.REPLACE_EXISTING)
          finally stream.close()
          target.toFile.deleteOnExit()
          System.load(target.toAbsolutePath.toString)
          loaded = Some(target)
    }

    def path: Path =
        loadOnce()
        loaded.getOrElse(throw new IllegalStateException("native library not loaded"))

    /** Directory name used by the build: macos-aarch64, linux-x86_64, ... */
    def platformName: String =
        val os     = System.getProperty("os.name", "").toLowerCase
        val arch   = System.getProperty("os.arch", "").toLowerCase
        val osName =
          if os.contains("mac") || os.contains("darwin") then "macos"
          else if os.contains("linux") then "linux"
          else os.replace(' ', '-')
        val archName =
          if arch == "x86_64" || arch == "amd64" then "x86_64"
          else if arch == "aarch64" || arch == "arm64" then "aarch64"
          else arch
        s"$osName-$archName"
  }

  /** Platform tag of the loaded library, e.g. `macos-aarch64`. */
  def platform: String = NativeLibrary.platformName

  /** Path of the native library extracted to a temp directory. */
  def libraryPath: String = NativeLibrary.path.toString
}
