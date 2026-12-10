# Blake3

BLAKE3 through the upstream C implementation, called from the JVM with the
[FFM API](https://openjdk.org/jeps/454) (`java.lang.foreign`). On Scala.js, the same API is polyfilled with the
pure Scala implementation [`pt.kcry:blake3`](https://github.com/kcrypt/scala-blake3).

The module is a `projectMatrix` with a JVM (`blake3`) and a JS (`blake3JS`) row:

* `src/main/scalajvm`: FFM facade (plus the Java `invokeExact` bridge), `src/main/c`: the one-shot C shim
* `src/main/scalajs`: polyfill delegating to `pt.kcry:blake3`
* `src/test/scala`: shared suite (test vectors, incremental, keyed, offsets) run on both platforms
* `src/test/scalajvm`: native library loading and cross-checks against `pt.kcry:blake3`

The sbt build (`blake3Library` task on the JVM row, `project/Blake3Native.scala`) downloads the pinned
[BLAKE3 release](https://github.com/BLAKE3-team/BLAKE3), verifies its SHA-256, compiles it for the host platform and
packages the result as the classpath resource `native/<os>-<arch>/libblake3.{dylib,so}`; `blake3.Blake3` extracts and
loads it on first use.

```
sbt blake3/test            # JVM: native build + test suite
sbt blake3JS/test          # JS: polyfill against the shared suite
```

## API

```scala
Blake3.hash(bytes)                       // one-shot, Array[Byte] (32 bytes)
Blake3.hash(bytes, outLen = 131)         // XOF output
Blake3.hashKeyed(key, bytes)             // keyed / MAC
Blake3.hashInto(bytes, off, len, out, outOff, outLen)

val h = Blake3.newHasher()               // incremental
try { h.update(chunk1); h.update(chunk2); h.finish() } finally h.close()
```

Digests are raw bytes; callers that need a textual form can use `java.util.HexFormat` on the result.

## Notes

* `Blake3.platform` and `Blake3.libraryPath` exist only on the JVM.
* JVM: requires JDK 22+ at runtime (FFM is final since JDK 22); the JVM row sets `-java-output-version:25`.
* Supported hosts: macOS (arm64 with NEON, x86_64 with the hand written amd64 assembly) and Linux (aarch64, x86_64);
  other architectures fall back to the portable C implementation.
* The one-shot path is optimised for small inputs: `src/main/c/blake3_shim.c` keeps the hasher state on the C stack
  (one downcall per hash), arguments are zero-copy heap segments, and the downcalls are bound with
  `Linker.Option.critical(true)` via the `invokeExact` bridge in `src/main/scalajvm/blake3/internal/Downcalls.java`
  (Scala cannot call signature-polymorphic methods).
* `CrossImplementationSuite` checks our digests against `pt.kcry:blake3` for inputs from 0 B to 1 MiB.
