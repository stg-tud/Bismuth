package blake3.internal;

import java.lang.foreign.MemorySegment;
import java.lang.invoke.MethodHandle;

/**
 * Bridges to {@link MethodHandle#invokeExact}, which is signature-polymorphic and
 * therefore cannot be called from Scala. {@code invokeWithArguments} (the Scala-friendly
 * alternative) boxes every argument and rebuilds a list per call, and it rejects
 * heap-backed segments - both are significant for small inputs.
 *
 * <p>Heap segments (e.g. {@code MemorySegment.ofArray(bytes)}) are pinned by the JDK for
 * the duration of these calls, so the native code can read an array in place and write
 * into an array in place: no intermediate buffer, no memcpy.
 */
public final class Downcalls {

  private Downcalls() {}

  /** void blake3_hasher_init(blake3_hasher *self) */
  public static void init(MethodHandle h, MemorySegment state) throws Throwable {
    h.invokeExact(state);
  }

  /** void blake3_hasher_init_keyed(blake3_hasher *self, const uint8_t key[32]) */
  public static void initKeyed(MethodHandle h, MemorySegment state, MemorySegment key) throws Throwable {
    h.invokeExact(state, key);
  }

  /** void blake3_hasher_update(blake3_hasher *self, const void *input, size_t len) */
  public static void update(MethodHandle h, MemorySegment state, MemorySegment input, long len)
      throws Throwable {
    h.invokeExact(state, input, len);
  }

  /** void blake3_hasher_finalize(const blake3_hasher *self, uint8_t *out, size_t len) */
  public static void finalizeHash(MethodHandle h, MemorySegment state, MemorySegment out, long len)
      throws Throwable {
    h.invokeExact(state, out, len);
  }

  /**
   * void blake3_hash_once(const void *input, size_t input_len, uint8_t *out, size_t out_len)
   * (shim in src/main/c: state lives on the C stack, one downcall for a whole hash)
   */
  public static void hashOnce(
      MethodHandle h, MemorySegment input, long inputLen, MemorySegment out, long outLen)
      throws Throwable {
    h.invokeExact(input, inputLen, out, outLen);
  }

  /** void blake3_hash_once_keyed(const uint8_t key[32], const void *in, size_t len, uint8_t *out, size_t outLen) */
  public static void hashOnceKeyed(
      MethodHandle h,
      MemorySegment key,
      MemorySegment input,
      long inputLen,
      MemorySegment out,
      long outLen)
      throws Throwable {
    h.invokeExact(key, input, inputLen, out, outLen);
  }
}
