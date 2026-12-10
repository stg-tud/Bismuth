/*
 * Small shim compiled into libblake3 by this project.
 *
 * The upstream API is hasher based: a one-shot hash needs three calls
 * (init, update, finalize) and a 1912-byte hasher state that the JVM side has to
 * allocate and own. These wrappers keep the state on the C stack, so the whole
 * hash is a single downcall from Java/Scala.
 */

#include <stdint.h>
#include <stddef.h>

#include "blake3.h"

void blake3_hash_once(const void *input, size_t input_len, uint8_t *out,
                      size_t out_len) {
  blake3_hasher hasher;
  blake3_hasher_init(&hasher);
  blake3_hasher_update(&hasher, input, input_len);
  blake3_hasher_finalize(&hasher, out, out_len);
}

void blake3_hash_once_keyed(const uint8_t key[BLAKE3_KEY_LEN], const void *input,
                            size_t input_len, uint8_t *out, size_t out_len) {
  blake3_hasher hasher;
  blake3_hasher_init_keyed(&hasher, key);
  blake3_hasher_update(&hasher, input, input_len);
  blake3_hasher_finalize(&hasher, out, out_len);
}
