#include <assert.h>

/* The builtins used by the test are replaced by instructions, but are still
   referenced. */
#define BUILTIN(name) void name(void) { assert(0); }

BUILTIN(caml_int64x2_low_of_int64);
BUILTIN(caml_int64x2_low_to_int64);
BUILTIN(caml_simd_vec128_interleave_high_64);
BUILTIN(caml_simd_vec128_interleave_low_64);
